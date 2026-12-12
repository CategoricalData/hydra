<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.validate.packaging

Generated from the kernel test module `hydra.core.test.validate.packaging` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/validate/packaging.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.annotations as annotations
import hydra.core.error.packaging as error.packaging
import hydra.core.lib.lists as lists
import hydra.core.lib.maps as maps
import hydra.core.lib.optionals as optionals
import hydra.core.lib.sets as sets
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.packaging as packaging
import hydra.core.print.error.packaging as print.error.packaging
import hydra.core.testing as testing
import hydra.core.typing as typing
import hydra.core.util as util
import hydra.core.validate.packaging as validate.packaging
import hydra.core.validation as validation
```

## validate.packaging

### checkConflictingModuleNames

#### empty package: no conflicts

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkConflictingModuleNames
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = []⟨packaging.Module⟩})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  none⟨error.packaging.InvalidPackageError⟩
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### single module: no conflicts

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkConflictingModuleNames
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = [
        packaging.Module{
          name = packaging.ModuleName{"hydra.foo"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.foo",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩}]})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  none⟨error.packaging.InvalidPackageError⟩
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### distinct lowercase namespaces: no conflicts

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkConflictingModuleNames
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = [
        packaging.Module{
          name = packaging.ModuleName{"hydra.foo"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.foo",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩},
        packaging.Module{
          name = packaging.ModuleName{"hydra.bar"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.bar",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩}]})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  none⟨error.packaging.InvalidPackageError⟩
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### case-insensitive collision: hydra.fooBar vs hydra.foobar

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkConflictingModuleNames
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = [
        packaging.Module{
          name = packaging.ModuleName{"hydra.fooBar"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.fooBar",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩},
        packaging.Module{
          name = packaging.ModuleName{"hydra.foobar"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.foobar",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩}]})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (given error.packaging.InvalidPackageError{
    conflictingModuleName = error.packaging.ConflictingModuleNameError{
      first = packaging.ModuleName{"hydra.fooBar"},
      second = packaging.ModuleName{"hydra.foobar"}}})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

### checkConflictingVariantNames

#### empty module: no conflicts

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkConflictingVariantNames
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = []⟨packaging.Definition⟩})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

### checkDefinitionDocumentation

#### empty module: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionDocumentation
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = []⟨packaging.Definition⟩})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### documented term def: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionDocumentation
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bar"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### undocumented term def: error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionDocumentation
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bar"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{literal = model.Literal{string = "value"}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (given error.packaging.InvalidModuleError{
    missingDocumentation = error.packaging.MissingDocumentationError{
      moduleName = packaging.ModuleName{"hydra.foo"},
      name = model.Name{"hydra.foo.bar"}}})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

### checkDefinitionNameConvention

#### empty module: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionNameConvention
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = []⟨packaging.Definition⟩})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### valid camelCase term def: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionNameConvention
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.someName"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### valid single-letter term def: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionNameConvention
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.x"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### underscore in term def name: error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionNameConvention
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bad_name"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (given error.packaging.InvalidModuleError{
    invalidDefinitionName = error.packaging.InvalidDefinitionNameError{
      moduleName = packaging.ModuleName{"hydra.foo"},
      name = model.Name{"hydra.foo.bad_name"},
      expectedConvention = util.CaseConvention{
        camel}}})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### uppercase-first term def name: error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionNameConvention
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.BadName"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (given error.packaging.InvalidModuleError{
    invalidDefinitionName = error.packaging.InvalidDefinitionNameError{
      moduleName = packaging.ModuleName{"hydra.foo"},
      name = model.Name{"hydra.foo.BadName"},
      expectedConvention = util.CaseConvention{
        camel}}})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

### checkDefinitionModuleNames

#### empty module: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionModuleNames
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = []⟨packaging.Definition⟩})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### definition with matching namespace: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionModuleNames
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bar"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### definition outside namespace: error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionModuleNames
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.baz.qux"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (given error.packaging.InvalidModuleError{
    definitionNotInModuleName = error.packaging.DefinitionNotInModuleNameError{
      moduleName = packaging.ModuleName{"hydra.foo"},
      name = model.Name{"hydra.baz.qux"}}})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

### checkDefinitionOrdering

#### empty module: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionOrdering
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = []⟨packaging.Definition⟩})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### single definition: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionOrdering
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.aaa"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### two definitions in order: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionOrdering
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.aaa"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}},
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bbb"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### two definitions out of order: error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionOrdering
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bbb"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}},
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.aaa"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (given error.packaging.InvalidModuleError{
    definitionsOutOfOrder = error.packaging.DefinitionsOutOfOrderError{
      moduleName = packaging.ModuleName{"hydra.foo"},
      precedingName = model.Name{"hydra.foo.bbb"},
      followingName = model.Name{"hydra.foo.aaa"}}})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### case-sensitive ASCII order (uppercase before lowercase)

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDefinitionOrdering
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.IndentedExpression"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}},
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.IndentStyle"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (given error.packaging.InvalidModuleError{
    definitionsOutOfOrder = error.packaging.DefinitionsOutOfOrderError{
      moduleName = packaging.ModuleName{"hydra.foo"},
      precedingName = model.Name{"hydra.foo.IndentedExpression"},
      followingName = model.Name{"hydra.foo.IndentStyle"}}})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

### checkDuplicateDefinitionNames

#### empty module: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDuplicateDefinitionNames
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = []⟨packaging.Definition⟩})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### distinct names: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDuplicateDefinitionNames
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.aaa"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}},
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bbb"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### duplicate names: error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkDuplicateDefinitionNames
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.aaa"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}},
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.aaa"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (given error.packaging.InvalidModuleError{
    duplicateDefinitionName = error.packaging.DuplicateDefinitionNameError{
      moduleName = packaging.ModuleName{"hydra.foo"},
      name = model.Name{"hydra.foo.aaa"}}})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

### checkDuplicateModuleNames

#### empty package: no error

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkDuplicateModuleNames
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = []⟨packaging.Module⟩})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  none⟨error.packaging.InvalidPackageError⟩
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### distinct namespaces: no error

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkDuplicateModuleNames
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = [
        packaging.Module{
          name = packaging.ModuleName{"hydra.foo"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.foo",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩},
        packaging.Module{
          name = packaging.ModuleName{"hydra.bar"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.bar",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩}]})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  none⟨error.packaging.InvalidPackageError⟩
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### duplicate namespaces: error

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkDuplicateModuleNames
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = [
        packaging.Module{
          name = packaging.ModuleName{"hydra.foo"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.foo",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩},
        packaging.Module{
          name = packaging.ModuleName{"hydra.foo"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.foo",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩}]})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (given error.packaging.InvalidPackageError{
    duplicateModuleName = error.packaging.DuplicateModuleNameError{
      moduleName = packaging.ModuleName{"hydra.foo"}}})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

### checkModuleNameConvention

#### single segment lowercase: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkModuleNameConvention
    packaging.Module{
      name = packaging.ModuleName{"hydra"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = []⟨packaging.Definition⟩})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### dotted lowercase: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkModuleNameConvention
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo.bar"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo.bar",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = []⟨packaging.Definition⟩})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### dotted camelCase segments: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkModuleNameConvention
    packaging.Module{
      name = packaging.ModuleName{"hydra.core.test.testGraph"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.core.test.testGraph",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = []⟨packaging.Definition⟩})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### uppercase first letter of segment: error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkModuleNameConvention
    packaging.Module{
      name = packaging.ModuleName{"hydra.Foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.Foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = []⟨packaging.Definition⟩})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (given error.packaging.InvalidModuleError{
    invalidModuleNameConvention = error.packaging.InvalidModuleNameConventionError{
      moduleName = packaging.ModuleName{"hydra.Foo"}}})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### underscore in segment: error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkModuleNameConvention
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo_bar"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo_bar",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = []⟨packaging.Definition⟩})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (given error.packaging.InvalidModuleError{
    invalidModuleNameConvention = error.packaging.InvalidModuleNameConventionError{
      moduleName = packaging.ModuleName{"hydra.foo_bar"}}})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

### checkModulePartition

#### empty universe: no error

```
actual: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        (validate.packaging.checkModulePartition []⟨(string, list packaging.ModuleName)⟩)))
    "]")
expected: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        []⟨error.packaging.InvalidPackageError⟩))
    "]")
```

#### single package, distinct namespaces: no error

```
actual: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        (validate.packaging.checkModulePartition
          [
            ("hydra-kernel", [packaging.ModuleName{"hydra.foo"}, packaging.ModuleName{"hydra.bar"}])⟨string⟩⟨list packaging.ModuleName⟩])))
    "]")
expected: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        []⟨error.packaging.InvalidPackageError⟩))
    "]")
```

#### two packages, distinct namespaces: no error

```
actual: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        (validate.packaging.checkModulePartition
          [
            ("hydra-kernel", [packaging.ModuleName{"hydra.foo"}])⟨string⟩⟨list packaging.ModuleName⟩,
            ("hydra-java", [packaging.ModuleName{"hydra.java.coder"}])⟨string⟩⟨list packaging.ModuleName⟩])))
    "]")
expected: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        []⟨error.packaging.InvalidPackageError⟩))
    "]")
```

#### same package repeats a namespace: not this check's concern, no error

```
actual: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        (validate.packaging.checkModulePartition
          [
            ("hydra-kernel", [packaging.ModuleName{"hydra.foo"}, packaging.ModuleName{"hydra.foo"}])⟨string⟩⟨list packaging.ModuleName⟩])))
    "]")
expected: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        []⟨error.packaging.InvalidPackageError⟩))
    "]")
```

#### two packages declare the same namespace: error

```
actual: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        (validate.packaging.checkModulePartition
          [
            ("hydra-kernel", [packaging.ModuleName{"hydra.foo"}])⟨string⟩⟨list packaging.ModuleName⟩,
            ("hydra-java", [packaging.ModuleName{"hydra.foo"}])⟨string⟩⟨list packaging.ModuleName⟩])))
    "]")
expected: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        [
          error.packaging.InvalidPackageError{
            moduleInMultiplePackages = error.packaging.ModuleInMultiplePackagesError{
              moduleName = packaging.ModuleName{"hydra.foo"},
              firstPackage = packaging.PackageName{"hydra-kernel"},
              secondPackage = packaging.PackageName{"hydra-java"}}}]))
    "]")
```

#### three packages, one namespace collides between the first two: single finding

```
actual: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        (validate.packaging.checkModulePartition
          [
            ("hydra-kernel", [packaging.ModuleName{"hydra.foo"}])⟨string⟩⟨list packaging.ModuleName⟩,
            ("hydra-java", [packaging.ModuleName{"hydra.foo"}])⟨string⟩⟨list packaging.ModuleName⟩,
            ("hydra-python", [packaging.ModuleName{"hydra.bar"}])⟨string⟩⟨list packaging.ModuleName⟩])))
    "]")
expected: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        [
          error.packaging.InvalidPackageError{
            moduleInMultiplePackages = error.packaging.ModuleInMultiplePackagesError{
              moduleName = packaging.ModuleName{"hydra.foo"},
              firstPackage = packaging.PackageName{"hydra-kernel"},
              secondPackage = packaging.PackageName{"hydra-java"}}}]))
    "]")
```

### checkNestedModuleNames

#### empty package: no error

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkNestedModuleNames
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = []⟨packaging.Module⟩})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  none⟨error.packaging.InvalidPackageError⟩
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### single module: no error

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkNestedModuleNames
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = [
        packaging.Module{
          name = packaging.ModuleName{"hydra.foo"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.foo",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩}]})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  none⟨error.packaging.InvalidPackageError⟩
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### unrelated namespaces: no error

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkNestedModuleNames
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = [
        packaging.Module{
          name = packaging.ModuleName{"hydra.foo"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.foo",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩},
        packaging.Module{
          name = packaging.ModuleName{"hydra.bar"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.bar",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩}]})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  none⟨error.packaging.InvalidPackageError⟩
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### sibling namespaces sharing a common (non-module) prefix, no nesting: no error

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkNestedModuleNames
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = [
        packaging.Module{
          name = packaging.ModuleName{"hydra.build.assembly"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.build.assembly",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩},
        packaging.Module{
          name = packaging.ModuleName{"hydra.build.modules"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.build.modules",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩}]})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  none⟨error.packaging.InvalidPackageError⟩
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### string-prefix but not dotted: no error (hydra.foo is not a prefix of hydra.foobar)

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkNestedModuleNames
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = [
        packaging.Module{
          name = packaging.ModuleName{"hydra.foo"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.foo",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩},
        packaging.Module{
          name = packaging.ModuleName{"hydra.foobar"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.foobar",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩}]})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  none⟨error.packaging.InvalidPackageError⟩
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### dotted-prefix nesting: error (outer defined before inner)

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkNestedModuleNames
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = [
        packaging.Module{
          name = packaging.ModuleName{"hydra.core.codegen"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.core.codegen",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩},
        packaging.Module{
          name = packaging.ModuleName{"hydra.core.codegen.docs"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.core.codegen.docs",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩}]})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (given error.packaging.InvalidPackageError{
    nestedModuleName = error.packaging.NestedModuleNameError{
      outer = packaging.ModuleName{"hydra.core.codegen"},
      inner = packaging.ModuleName{"hydra.core.codegen.docs"}}})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### dotted-prefix nesting: error (inner defined before outer)

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkNestedModuleNames
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = [
        packaging.Module{
          name = packaging.ModuleName{"hydra.core.codegen.docs"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.core.codegen.docs",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩},
        packaging.Module{
          name = packaging.ModuleName{"hydra.core.codegen"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.core.codegen",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩}]})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (given error.packaging.InvalidPackageError{
    nestedModuleName = error.packaging.NestedModuleNameError{
      outer = packaging.ModuleName{"hydra.core.codegen"},
      inner = packaging.ModuleName{"hydra.core.codegen.docs"}}})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

### checkPackageNameConvention

#### single lowercase segment: no error

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkPackageNameConvention
    packaging.Package{
      name = packaging.PackageName{"hydra"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package hydra",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = []⟨packaging.Module⟩})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  none⟨error.packaging.InvalidPackageError⟩
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### hyphen-separated lowercase: no error

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkPackageNameConvention
    packaging.Package{
      name = packaging.PackageName{"hydra-kernel"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package hydra-kernel",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = []⟨packaging.Module⟩})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  none⟨error.packaging.InvalidPackageError⟩
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### uppercase first letter: error

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkPackageNameConvention
    packaging.Package{
      name = packaging.PackageName{"Hydra-kernel"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package Hydra-kernel",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = []⟨packaging.Module⟩})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (given error.packaging.InvalidPackageError{
    invalidPackageName = error.packaging.InvalidPackageNameError{
      packageName = packaging.PackageName{"Hydra-kernel"}}})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### underscore separator: error

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkPackageNameConvention
    packaging.Package{
      name = packaging.PackageName{"hydra_kernel"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package hydra_kernel",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = []⟨packaging.Module⟩})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (given error.packaging.InvalidPackageError{
    invalidPackageName = error.packaging.InvalidPackageNameError{
      packageName = packaging.PackageName{"hydra_kernel"}}})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### dot separator: error

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.checkPackageNameConvention
    packaging.Package{
      name = packaging.PackageName{"hydra.kernel"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package hydra.kernel",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = []⟨packaging.Module⟩})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (given error.packaging.InvalidPackageError{
    invalidPackageName = error.packaging.InvalidPackageNameError{
      packageName = packaging.PackageName{"hydra.kernel"}}})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

### checkParameterNameMismatch

#### no signature: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkParameterNameMismatch
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bar"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### signature names match the lambdas: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkParameterNameMismatch
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bar"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = given typing.TermSignature{
                typeParameters = []⟨typing.TypeParameter⟩,
                parameters = [
                  typing.Parameter{
                    name = given model.Name{"x"},
                    description = none⟨string⟩,
                    type = model.Type{variable = model.Name{"hydra.foo.T"}},
                    isLazy = false,
                    annotations = none⟨map model.Name model.Term⟩},
                  typing.Parameter{
                    name = given model.Name{"y"},
                    description = none⟨string⟩,
                    type = model.Type{variable = model.Name{"hydra.foo.T"}},
                    isLazy = false,
                    annotations = none⟨map model.Name model.Term⟩}],
                result = typing.Result{
                  description = none⟨string⟩,
                  type = model.Type{
                    variable = model.Name{"hydra.foo.T"}},
                  annotations = none⟨map model.Name model.Term⟩}},
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"y"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          literal = model.Literal{
                            string = "value"}}}}}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### unnamed signature parameters are not checked

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkParameterNameMismatch
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bar"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = given typing.TermSignature{
                typeParameters = []⟨typing.TypeParameter⟩,
                parameters = [
                  typing.Parameter{
                    name = none⟨model.Name⟩,
                    description = none⟨string⟩,
                    type = model.Type{variable = model.Name{"hydra.foo.T"}},
                    isLazy = false,
                    annotations = none⟨map model.Name model.Term⟩},
                  typing.Parameter{
                    name = none⟨model.Name⟩,
                    description = none⟨string⟩,
                    type = model.Type{variable = model.Name{"hydra.foo.T"}},
                    isLazy = false,
                    annotations = none⟨map model.Name model.Term⟩}],
                result = typing.Result{
                  description = none⟨string⟩,
                  type = model.Type{
                    variable = model.Name{"hydra.foo.T"}},
                  annotations = none⟨map model.Name model.Term⟩}},
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"y"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          literal = model.Literal{
                            string = "value"}}}}}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### synthesized arg<i> names are not checked

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkParameterNameMismatch
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bar"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = given typing.TermSignature{
                typeParameters = []⟨typing.TypeParameter⟩,
                parameters = [
                  typing.Parameter{
                    name = given model.Name{"arg0"},
                    description = none⟨string⟩,
                    type = model.Type{variable = model.Name{"hydra.foo.T"}},
                    isLazy = false,
                    annotations = none⟨map model.Name model.Term⟩},
                  typing.Parameter{
                    name = given model.Name{"arg1"},
                    description = none⟨string⟩,
                    type = model.Type{variable = model.Name{"hydra.foo.T"}},
                    isLazy = false,
                    annotations = none⟨map model.Name model.Term⟩}],
                result = typing.Result{
                  description = none⟨string⟩,
                  type = model.Type{
                    variable = model.Name{"hydra.foo.T"}},
                  annotations = none⟨map model.Name model.Term⟩}},
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"y"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          literal = model.Literal{
                            string = "value"}}}}}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### an arg<i> name at another position is checked

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkParameterNameMismatch
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bar"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = given typing.TermSignature{
                typeParameters = []⟨typing.TypeParameter⟩,
                parameters = [
                  typing.Parameter{
                    name = given model.Name{"arg1"},
                    description = none⟨string⟩,
                    type = model.Type{variable = model.Name{"hydra.foo.T"}},
                    isLazy = false,
                    annotations = none⟨map model.Name model.Term⟩}],
                result = typing.Result{
                  description = none⟨string⟩,
                  type = model.Type{
                    variable = model.Name{"hydra.foo.T"}},
                  annotations = none⟨map model.Name model.Term⟩}},
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        string = "value"}}}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (given error.packaging.InvalidModuleError{
    parameterNameMismatch = error.packaging.ParameterNameMismatchError{
      moduleName = packaging.ModuleName{"hydra.foo"},
      name = model.Name{"hydra.foo.bar"},
      position = 0:int32,
      signatureName = model.Name{"arg1"},
      binderName = model.Name{"x"}}})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### a signature name which differs from its lambda: error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkParameterNameMismatch
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bar"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = given typing.TermSignature{
                typeParameters = []⟨typing.TypeParameter⟩,
                parameters = [
                  typing.Parameter{
                    name = given model.Name{"x"},
                    description = none⟨string⟩,
                    type = model.Type{variable = model.Name{"hydra.foo.T"}},
                    isLazy = false,
                    annotations = none⟨map model.Name model.Term⟩},
                  typing.Parameter{
                    name = given model.Name{"y"},
                    description = none⟨string⟩,
                    type = model.Type{variable = model.Name{"hydra.foo.T"}},
                    isLazy = false,
                    annotations = none⟨map model.Name model.Term⟩}],
                result = typing.Result{
                  description = none⟨string⟩,
                  type = model.Type{
                    variable = model.Name{"hydra.foo.T"}},
                  annotations = none⟨map model.Name model.Term⟩}},
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"z"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          literal = model.Literal{
                            string = "value"}}}}}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (given error.packaging.InvalidModuleError{
    parameterNameMismatch = error.packaging.ParameterNameMismatchError{
      moduleName = packaging.ModuleName{"hydra.foo"},
      name = model.Name{"hydra.foo.bar"},
      position = 1:int32,
      signatureName = model.Name{"y"},
      binderName = model.Name{"z"}}})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

### checkPrimitiveParameterNames

#### all parameters named: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkPrimitiveParameterNames
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          primitive = packaging.PrimitiveDefinition{
            name = model.Name{"hydra.foo.prim"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = typing.TermSignature{
              typeParameters = []⟨typing.TypeParameter⟩,
              parameters = [
                typing.Parameter{
                  name = given model.Name{"x"},
                  description = none⟨string⟩,
                  type = model.Type{variable = model.Name{"hydra.foo.T"}},
                  isLazy = false,
                  annotations = none⟨map model.Name model.Term⟩},
                typing.Parameter{
                  name = given model.Name{"y"},
                  description = none⟨string⟩,
                  type = model.Type{variable = model.Name{"hydra.foo.T"}},
                  isLazy = false,
                  annotations = none⟨map model.Name model.Term⟩}],
              result = typing.Result{
                description = none⟨string⟩,
                type = model.Type{
                  variable = model.Name{"hydra.foo.T"}},
                annotations = none⟨map model.Name model.Term⟩}},
            isPure = true,
            isTotal = true,
            defaultImplementation = none⟨model.Term⟩}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### an unnamed parameter: error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.checkPrimitiveParameterNames
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          primitive = packaging.PrimitiveDefinition{
            name = model.Name{"hydra.foo.prim"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = typing.TermSignature{
              typeParameters = []⟨typing.TypeParameter⟩,
              parameters = [
                typing.Parameter{
                  name = given model.Name{"x"},
                  description = none⟨string⟩,
                  type = model.Type{variable = model.Name{"hydra.foo.T"}},
                  isLazy = false,
                  annotations = none⟨map model.Name model.Term⟩},
                typing.Parameter{
                  name = none⟨model.Name⟩,
                  description = none⟨string⟩,
                  type = model.Type{variable = model.Name{"hydra.foo.T"}},
                  isLazy = false,
                  annotations = none⟨map model.Name model.Term⟩}],
              result = typing.Result{
                description = none⟨string⟩,
                type = model.Type{
                  variable = model.Name{"hydra.foo.T"}},
                annotations = none⟨map model.Name model.Term⟩}},
            isPure = true,
            isTotal = true,
            defaultImplementation = none⟨model.Term⟩}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (given error.packaging.InvalidModuleError{
    unnamedPrimitiveParameter = error.packaging.UnnamedPrimitiveParameterError{
      moduleName = packaging.ModuleName{"hydra.foo"},
      name = model.Name{"hydra.foo.prim"},
      position = 1:int32}})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

### checkUndeclaredDependencies

#### single module, no references: no error

```
actual: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        (validate.packaging.checkUndeclaredDependencies
          (validate.packaging.undeclaredDependencyOwners
            [
              packaging.Module{
                name = packaging.ModuleName{"hydra.foo"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.foo",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.a"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{
                        annotated = model.AnnotatedTerm{
                          body = model.Term{
                            literal = model.Literal{
                              string = "value"}},
                          annotation = annotations.wrapAnnotationMap
                              (maps.fromList⟨model.Name⟩⟨model.Term⟩
                                [
                                  (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]}])
          sets.empty⟨model.Name⟩
          packaging.Module{
            name = packaging.ModuleName{"hydra.foo"},
            metadata = given packaging.EntityMetadata{
                description = given "Test module hydra.foo",
                comments = []⟨string⟩,
                seeAlso = []⟨packaging.EntityReference⟩,
                lifecycle = none⟨packaging.LifecycleInfo⟩,
                provisions = []⟨packaging.Provision⟩},
            dependencies = []⟨packaging.ModuleDependency⟩,
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"hydra.foo.a"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    annotated = model.AnnotatedTerm{
                      body = model.Term{
                        literal = model.Literal{
                          string = "value"}},
                      annotation = annotations.wrapAnnotationMap
                          (maps.fromList⟨model.Name⟩⟨model.Term⟩
                            [
                              (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})))
    "]")
expected: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        []⟨error.packaging.InvalidPackageError⟩))
    "]")
```

#### declared dependency covers the reference: no error

```
actual: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        (validate.packaging.checkUndeclaredDependencies
          (validate.packaging.undeclaredDependencyOwners
            [
              packaging.Module{
                name = packaging.ModuleName{"hydra.bar"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.bar",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.bar.b"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{
                        annotated = model.AnnotatedTerm{
                          body = model.Term{
                            literal = model.Literal{
                              string = "value"}},
                          annotation = annotations.wrapAnnotationMap
                              (maps.fromList⟨model.Name⟩⟨model.Term⟩
                                [
                                  (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]},
              packaging.Module{
                name = packaging.ModuleName{"hydra.foo"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.foo",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.bar"}, package = none⟨packaging.PackageName⟩}],
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.a"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{variable = model.Name{"hydra.bar.b"}}}}]}])
          sets.empty⟨model.Name⟩
          packaging.Module{
            name = packaging.ModuleName{"hydra.foo"},
            metadata = given packaging.EntityMetadata{
                description = given "Test module hydra.foo",
                comments = []⟨string⟩,
                seeAlso = []⟨packaging.EntityReference⟩,
                lifecycle = none⟨packaging.LifecycleInfo⟩,
                provisions = []⟨packaging.Provision⟩},
            dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.bar"}, package = none⟨packaging.PackageName⟩}],
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"hydra.foo.a"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{variable = model.Name{"hydra.bar.b"}}}}]})))
    "]")
expected: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        []⟨error.packaging.InvalidPackageError⟩))
    "]")
```

#### #555 regression: reference to another module's symbol with no declared dependency: error

```
actual: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        (validate.packaging.checkUndeclaredDependencies
          (validate.packaging.undeclaredDependencyOwners
            [
              packaging.Module{
                name = packaging.ModuleName{"hydra.core.dsls"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.core.dsls",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.core.dsls.dslModuleName"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{
                        annotated = model.AnnotatedTerm{
                          body = model.Term{
                            literal = model.Literal{
                              string = "value"}},
                          annotation = annotations.wrapAnnotationMap
                              (maps.fromList⟨model.Name⟩⟨model.Term⟩
                                [
                                  (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]},
              packaging.Module{
                name = packaging.ModuleName{"hydra.build.routing"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.build.routing",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.build.routing.route"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{
                        variable = model.Name{"hydra.core.dsls.dslModuleName"}}}}]}])
          sets.empty⟨model.Name⟩
          packaging.Module{
            name = packaging.ModuleName{"hydra.build.routing"},
            metadata = given packaging.EntityMetadata{
                description = given "Test module hydra.build.routing",
                comments = []⟨string⟩,
                seeAlso = []⟨packaging.EntityReference⟩,
                lifecycle = none⟨packaging.LifecycleInfo⟩,
                provisions = []⟨packaging.Provision⟩},
            dependencies = []⟨packaging.ModuleDependency⟩,
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"hydra.build.routing.route"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    variable = model.Name{"hydra.core.dsls.dslModuleName"}}}}]})))
    "]")
expected: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        [
          error.packaging.InvalidPackageError{
            undeclaredDependency = error.packaging.UndeclaredDependencyError{
              moduleName = packaging.ModuleName{"hydra.build.routing"},
              referencedName = model.Name{"hydra.core.dsls.dslModuleName"},
              owningModuleName = packaging.ModuleName{"hydra.core.dsls"}}}]))
    "]")
```

#### transitive-only dependency does not satisfy one-hop: error

```
actual: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        (validate.packaging.checkUndeclaredDependencies
          (validate.packaging.undeclaredDependencyOwners
            [
              packaging.Module{
                name = packaging.ModuleName{"hydra.baz"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.baz",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.baz.c"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{
                        annotated = model.AnnotatedTerm{
                          body = model.Term{
                            literal = model.Literal{
                              string = "value"}},
                          annotation = annotations.wrapAnnotationMap
                              (maps.fromList⟨model.Name⟩⟨model.Term⟩
                                [
                                  (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]},
              packaging.Module{
                name = packaging.ModuleName{"hydra.bar"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.bar",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.baz"}, package = none⟨packaging.PackageName⟩}],
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.bar.b"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{
                        annotated = model.AnnotatedTerm{
                          body = model.Term{
                            literal = model.Literal{
                              string = "value"}},
                          annotation = annotations.wrapAnnotationMap
                              (maps.fromList⟨model.Name⟩⟨model.Term⟩
                                [
                                  (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]},
              packaging.Module{
                name = packaging.ModuleName{"hydra.foo"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.foo",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.bar"}, package = none⟨packaging.PackageName⟩}],
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.a"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{variable = model.Name{"hydra.baz.c"}}}}]}])
          sets.empty⟨model.Name⟩
          packaging.Module{
            name = packaging.ModuleName{"hydra.foo"},
            metadata = given packaging.EntityMetadata{
                description = given "Test module hydra.foo",
                comments = []⟨string⟩,
                seeAlso = []⟨packaging.EntityReference⟩,
                lifecycle = none⟨packaging.LifecycleInfo⟩,
                provisions = []⟨packaging.Provision⟩},
            dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.bar"}, package = none⟨packaging.PackageName⟩}],
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"hydra.foo.a"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{variable = model.Name{"hydra.baz.c"}}}}]})))
    "]")
expected: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        [
          error.packaging.InvalidPackageError{
            undeclaredDependency = error.packaging.UndeclaredDependencyError{
              moduleName = packaging.ModuleName{"hydra.foo"},
              referencedName = model.Name{"hydra.baz.c"},
              owningModuleName = packaging.ModuleName{"hydra.baz"}}}]))
    "]")
```

#### reference to a name with no known owner (e.g. a typo): no error

```
actual: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        (validate.packaging.checkUndeclaredDependencies
          (validate.packaging.undeclaredDependencyOwners
            [
              packaging.Module{
                name = packaging.ModuleName{"hydra.foo"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.foo",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.a"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{
                        variable = model.Name{"hydra.nonexistent.thing"}}}}]}])
          sets.empty⟨model.Name⟩
          packaging.Module{
            name = packaging.ModuleName{"hydra.foo"},
            metadata = given packaging.EntityMetadata{
                description = given "Test module hydra.foo",
                comments = []⟨string⟩,
                seeAlso = []⟨packaging.EntityReference⟩,
                lifecycle = none⟨packaging.LifecycleInfo⟩,
                provisions = []⟨packaging.Provision⟩},
            dependencies = []⟨packaging.ModuleDependency⟩,
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"hydra.foo.a"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    variable = model.Name{"hydra.nonexistent.thing"}}}}]})))
    "]")
expected: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        []⟨error.packaging.InvalidPackageError⟩))
    "]")
```

#### reference to a primitive name: excluded, no error

```
actual: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        (validate.packaging.checkUndeclaredDependencies
          (validate.packaging.undeclaredDependencyOwners
            [
              packaging.Module{
                name = packaging.ModuleName{"hydra.core.lib.lists"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.core.lib.lists",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.core.lib.lists.map"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{
                        annotated = model.AnnotatedTerm{
                          body = model.Term{
                            literal = model.Literal{
                              string = "value"}},
                          annotation = annotations.wrapAnnotationMap
                              (maps.fromList⟨model.Name⟩⟨model.Term⟩
                                [
                                  (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]},
              packaging.Module{
                name = packaging.ModuleName{"hydra.foo"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.foo",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.a"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{
                        variable = model.Name{"hydra.core.lib.lists.map"}}}}]}])
          (sets.fromList⟨model.Name⟩ [model.Name{"hydra.core.lib.lists.map"}])
          packaging.Module{
            name = packaging.ModuleName{"hydra.foo"},
            metadata = given packaging.EntityMetadata{
                description = given "Test module hydra.foo",
                comments = []⟨string⟩,
                seeAlso = []⟨packaging.EntityReference⟩,
                lifecycle = none⟨packaging.LifecycleInfo⟩,
                provisions = []⟨packaging.Provision⟩},
            dependencies = []⟨packaging.ModuleDependency⟩,
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"hydra.foo.a"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    variable = model.Name{"hydra.core.lib.lists.map"}}}}]})))
    "]")
expected: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        []⟨error.packaging.InvalidPackageError⟩))
    "]")
```

#### self-reference within the same module: no error

```
actual: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        (validate.packaging.checkUndeclaredDependencies
          (validate.packaging.undeclaredDependencyOwners
            [
              packaging.Module{
                name = packaging.ModuleName{"hydra.foo"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.foo",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.a"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{
                        annotated = model.AnnotatedTerm{
                          body = model.Term{
                            literal = model.Literal{
                              string = "value"}},
                          annotation = annotations.wrapAnnotationMap
                              (maps.fromList⟨model.Name⟩⟨model.Term⟩
                                [
                                  (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}},
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.b"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{variable = model.Name{"hydra.foo.a"}}}}]}])
          sets.empty⟨model.Name⟩
          packaging.Module{
            name = packaging.ModuleName{"hydra.foo"},
            metadata = given packaging.EntityMetadata{
                description = given "Test module hydra.foo",
                comments = []⟨string⟩,
                seeAlso = []⟨packaging.EntityReference⟩,
                lifecycle = none⟨packaging.LifecycleInfo⟩,
                provisions = []⟨packaging.Provision⟩},
            dependencies = []⟨packaging.ModuleDependency⟩,
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"hydra.foo.a"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    annotated = model.AnnotatedTerm{
                      body = model.Term{
                        literal = model.Literal{
                          string = "value"}},
                      annotation = annotations.wrapAnnotationMap
                          (maps.fromList⟨model.Name⟩⟨model.Term⟩
                            [
                              (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}},
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"hydra.foo.b"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{variable = model.Name{"hydra.foo.a"}}}}]})))
    "]")
expected: strings.concat2
  "["
  (strings.concat2
    (strings.join
      ";"
      (lists.map⟨error.packaging.InvalidPackageError⟩⟨string⟩
        (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
        []⟨error.packaging.InvalidPackageError⟩))
    "]")
```

### kernelModule (orchestrator)

#### valid module: no error

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.kernelModule
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bar"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  none⟨error.packaging.InvalidModuleError⟩
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### missing documentation surfaces

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.kernelModule
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bar"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{literal = model.Literal{string = "value"}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (given error.packaging.InvalidModuleError{
    missingDocumentation = error.packaging.MissingDocumentationError{
      moduleName = packaging.ModuleName{"hydra.foo"},
      name = model.Name{"hydra.foo.bar"}}})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

#### out-of-order definitions surface

```
actual: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (validate.packaging.kernelModule
    packaging.Module{
      name = packaging.ModuleName{"hydra.foo"},
      metadata = given packaging.EntityMetadata{
          description = given "Test module hydra.foo",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.bbb"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}},
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.foo.aaa"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = none⟨typing.TermSignature⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "value"}},
                annotation = annotations.wrapAnnotationMap
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [
                        (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
expected: optionals.match⟨error.packaging.InvalidModuleError⟩⟨string⟩
  (given error.packaging.InvalidModuleError{
    definitionsOutOfOrder = error.packaging.DefinitionsOutOfOrderError{
      moduleName = packaging.ModuleName{"hydra.foo"},
      precedingName = model.Name{"hydra.foo.bbb"},
      followingName = model.Name{"hydra.foo.aaa"}}})
  "valid"
  (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
```

### kernelPackage (orchestrator)

#### valid package: no error

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.kernelPackage
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = [
        packaging.Module{
          name = packaging.ModuleName{"hydra.foo"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.foo",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = [
            packaging.Definition{
              term = packaging.TermDefinition{
                name = model.Name{"hydra.foo.bar"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{
                  annotated = model.AnnotatedTerm{
                    body = model.Term{
                      literal = model.Literal{
                        string = "value"}},
                    annotation = annotations.wrapAnnotationMap
                        (maps.fromList⟨model.Name⟩⟨model.Term⟩
                          [
                            (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]}]})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  none⟨error.packaging.InvalidPackageError⟩
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### invalid package name surfaces first

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.kernelPackage
    packaging.Package{
      name = packaging.PackageName{"BadName"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package BadName",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = [
        packaging.Module{
          name = packaging.ModuleName{"hydra.foo"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.foo",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = [
            packaging.Definition{
              term = packaging.TermDefinition{
                name = model.Name{"hydra.foo.bar"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{
                  annotated = model.AnnotatedTerm{
                    body = model.Term{
                      literal = model.Literal{
                        string = "value"}},
                    annotation = annotations.wrapAnnotationMap
                        (maps.fromList⟨model.Name⟩⟨model.Term⟩
                          [
                            (model.Name{"description"}, model.Term{literal = model.Literal{string = "test description"}})⟨model.Name⟩⟨model.Term⟩])}}}}]}]})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (given error.packaging.InvalidPackageError{
    invalidPackageName = error.packaging.InvalidPackageNameError{
      packageName = packaging.PackageName{"BadName"}}})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### conflicting module name surfaces

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.kernelPackage
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = [
        packaging.Module{
          name = packaging.ModuleName{"hydra.foo"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.foo",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩},
        packaging.Module{
          name = packaging.ModuleName{"hydra.foo"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.foo",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩}]})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (given error.packaging.InvalidPackageError{
    conflictingModuleName = error.packaging.ConflictingModuleNameError{
      first = packaging.ModuleName{"hydra.foo"},
      second = packaging.ModuleName{"hydra.foo"}}})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

#### nested module name surfaces

```
actual: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (validate.packaging.kernelPackage
    packaging.Package{
      name = packaging.PackageName{"test-pkg"},
      metadata = given packaging.EntityMetadata{
          description = given "Test package test-pkg",
          comments = []⟨string⟩,
          seeAlso = []⟨packaging.EntityReference⟩,
          lifecycle = none⟨packaging.LifecycleInfo⟩,
          provisions = []⟨packaging.Provision⟩},
      dependencies = []⟨packaging.PackageDependency⟩,
      modules = [
        packaging.Module{
          name = packaging.ModuleName{"hydra.core.codegen"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.core.codegen",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩},
        packaging.Module{
          name = packaging.ModuleName{"hydra.core.codegen.docs"},
          metadata = given packaging.EntityMetadata{
              description = given "Test module hydra.core.codegen.docs",
              comments = []⟨string⟩,
              seeAlso = []⟨packaging.EntityReference⟩,
              lifecycle = none⟨packaging.LifecycleInfo⟩,
              provisions = []⟨packaging.Provision⟩},
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = []⟨packaging.Definition⟩}]})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
expected: optionals.match⟨error.packaging.InvalidPackageError⟩⟨string⟩
  (given error.packaging.InvalidPackageError{
    nestedModuleName = error.packaging.NestedModuleNameError{
      outer = packaging.ModuleName{"hydra.core.codegen"},
      inner = packaging.ModuleName{"hydra.core.codegen.docs"}}})
  "valid"
  (λe:error.packaging.InvalidPackageError. print.error.packaging.invalidPackageError e)
```

### profile-aware behaviour

#### multi-error accumulation: two distinct rules produce two findings

```
actual: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
          (validation.ValidationResult/errors⟨error.packaging.InvalidModuleError⟩
            (validate.packaging.module
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩
                    [
                      model.Name{"hydra.core.error.packaging.InvalidModuleError.missingDocumentation"},
                      model.Name{"hydra.core.error.packaging.InvalidModuleError.duplicateDefinitionName"}],
                warningRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                maxErrors = 5:int32,
                maxWarnings = 5:int32}
              validation.ValidationResult{
                errors = []⟨error.packaging.InvalidModuleError⟩,
                warnings = []⟨error.packaging.InvalidModuleError⟩}⟨error.packaging.InvalidModuleError⟩
              packaging.Module{
                name = packaging.ModuleName{"hydra.foo"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.foo",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}},
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}}]}))))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λw:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError w)
          (validation.ValidationResult/warnings⟨error.packaging.InvalidModuleError⟩
            (validate.packaging.module
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩
                    [
                      model.Name{"hydra.core.error.packaging.InvalidModuleError.missingDocumentation"},
                      model.Name{"hydra.core.error.packaging.InvalidModuleError.duplicateDefinitionName"}],
                warningRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                maxErrors = 5:int32,
                maxWarnings = 5:int32}
              validation.ValidationResult{
                errors = []⟨error.packaging.InvalidModuleError⟩,
                warnings = []⟨error.packaging.InvalidModuleError⟩}⟨error.packaging.InvalidModuleError⟩
              packaging.Module{
                name = packaging.ModuleName{"hydra.foo"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.foo",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}},
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}}]}))))
      "]"))
expected: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
          (validation.ValidationResult/errors⟨error.packaging.InvalidModuleError⟩
            validation.ValidationResult{
              errors = [
                error.packaging.InvalidModuleError{
                  missingDocumentation = error.packaging.MissingDocumentationError{
                    moduleName = packaging.ModuleName{"hydra.foo"},
                    name = model.Name{"hydra.foo.aaa"}}},
                error.packaging.InvalidModuleError{
                  duplicateDefinitionName = error.packaging.DuplicateDefinitionNameError{
                    moduleName = packaging.ModuleName{"hydra.foo"},
                    name = model.Name{"hydra.foo.aaa"}}}],
              warnings = []⟨error.packaging.InvalidModuleError⟩}⟨error.packaging.InvalidModuleError⟩)))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λw:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError w)
          (validation.ValidationResult/warnings⟨error.packaging.InvalidModuleError⟩
            validation.ValidationResult{
              errors = [
                error.packaging.InvalidModuleError{
                  missingDocumentation = error.packaging.MissingDocumentationError{
                    moduleName = packaging.ModuleName{"hydra.foo"},
                    name = model.Name{"hydra.foo.aaa"}}},
                error.packaging.InvalidModuleError{
                  duplicateDefinitionName = error.packaging.DuplicateDefinitionNameError{
                    moduleName = packaging.ModuleName{"hydra.foo"},
                    name = model.Name{"hydra.foo.aaa"}}}],
              warnings = []⟨error.packaging.InvalidModuleError⟩}⟨error.packaging.InvalidModuleError⟩)))
      "]"))
```

#### warning classification: both rules demoted to warnings

```
actual: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
          (validation.ValidationResult/errors⟨error.packaging.InvalidModuleError⟩
            (validate.packaging.module
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                warningRules = sets.fromList⟨model.Name⟩
                    [
                      model.Name{"hydra.core.error.packaging.InvalidModuleError.missingDocumentation"},
                      model.Name{"hydra.core.error.packaging.InvalidModuleError.duplicateDefinitionName"}],
                maxErrors = 5:int32,
                maxWarnings = 5:int32}
              validation.ValidationResult{
                errors = []⟨error.packaging.InvalidModuleError⟩,
                warnings = []⟨error.packaging.InvalidModuleError⟩}⟨error.packaging.InvalidModuleError⟩
              packaging.Module{
                name = packaging.ModuleName{"hydra.foo"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.foo",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}},
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}}]}))))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λw:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError w)
          (validation.ValidationResult/warnings⟨error.packaging.InvalidModuleError⟩
            (validate.packaging.module
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                warningRules = sets.fromList⟨model.Name⟩
                    [
                      model.Name{"hydra.core.error.packaging.InvalidModuleError.missingDocumentation"},
                      model.Name{"hydra.core.error.packaging.InvalidModuleError.duplicateDefinitionName"}],
                maxErrors = 5:int32,
                maxWarnings = 5:int32}
              validation.ValidationResult{
                errors = []⟨error.packaging.InvalidModuleError⟩,
                warnings = []⟨error.packaging.InvalidModuleError⟩}⟨error.packaging.InvalidModuleError⟩
              packaging.Module{
                name = packaging.ModuleName{"hydra.foo"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.foo",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}},
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}}]}))))
      "]"))
expected: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
          (validation.ValidationResult/errors⟨error.packaging.InvalidModuleError⟩
            validation.ValidationResult{
              errors = []⟨error.packaging.InvalidModuleError⟩,
              warnings = [
                error.packaging.InvalidModuleError{
                  missingDocumentation = error.packaging.MissingDocumentationError{
                    moduleName = packaging.ModuleName{"hydra.foo"},
                    name = model.Name{"hydra.foo.aaa"}}},
                error.packaging.InvalidModuleError{
                  duplicateDefinitionName = error.packaging.DuplicateDefinitionNameError{
                    moduleName = packaging.ModuleName{"hydra.foo"},
                    name = model.Name{"hydra.foo.aaa"}}}]}⟨error.packaging.InvalidModuleError⟩)))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λw:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError w)
          (validation.ValidationResult/warnings⟨error.packaging.InvalidModuleError⟩
            validation.ValidationResult{
              errors = []⟨error.packaging.InvalidModuleError⟩,
              warnings = [
                error.packaging.InvalidModuleError{
                  missingDocumentation = error.packaging.MissingDocumentationError{
                    moduleName = packaging.ModuleName{"hydra.foo"},
                    name = model.Name{"hydra.foo.aaa"}}},
                error.packaging.InvalidModuleError{
                  duplicateDefinitionName = error.packaging.DuplicateDefinitionNameError{
                    moduleName = packaging.ModuleName{"hydra.foo"},
                    name = model.Name{"hydra.foo.aaa"}}}]}⟨error.packaging.InvalidModuleError⟩)))
      "]"))
```

#### rule disabling: duplicate-name rule omitted from profile

```
actual: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
          (validation.ValidationResult/errors⟨error.packaging.InvalidModuleError⟩
            (validate.packaging.module
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩
                    [model.Name{"hydra.core.error.packaging.InvalidModuleError.missingDocumentation"}],
                warningRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                maxErrors = 5:int32,
                maxWarnings = 5:int32}
              validation.ValidationResult{
                errors = []⟨error.packaging.InvalidModuleError⟩,
                warnings = []⟨error.packaging.InvalidModuleError⟩}⟨error.packaging.InvalidModuleError⟩
              packaging.Module{
                name = packaging.ModuleName{"hydra.foo"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.foo",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}},
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}}]}))))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λw:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError w)
          (validation.ValidationResult/warnings⟨error.packaging.InvalidModuleError⟩
            (validate.packaging.module
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩
                    [model.Name{"hydra.core.error.packaging.InvalidModuleError.missingDocumentation"}],
                warningRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                maxErrors = 5:int32,
                maxWarnings = 5:int32}
              validation.ValidationResult{
                errors = []⟨error.packaging.InvalidModuleError⟩,
                warnings = []⟨error.packaging.InvalidModuleError⟩}⟨error.packaging.InvalidModuleError⟩
              packaging.Module{
                name = packaging.ModuleName{"hydra.foo"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.foo",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}},
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}}]}))))
      "]"))
expected: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
          (validation.ValidationResult/errors⟨error.packaging.InvalidModuleError⟩
            validation.ValidationResult{
              errors = [
                error.packaging.InvalidModuleError{
                  missingDocumentation = error.packaging.MissingDocumentationError{
                    moduleName = packaging.ModuleName{"hydra.foo"},
                    name = model.Name{"hydra.foo.aaa"}}}],
              warnings = []⟨error.packaging.InvalidModuleError⟩}⟨error.packaging.InvalidModuleError⟩)))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λw:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError w)
          (validation.ValidationResult/warnings⟨error.packaging.InvalidModuleError⟩
            validation.ValidationResult{
              errors = [
                error.packaging.InvalidModuleError{
                  missingDocumentation = error.packaging.MissingDocumentationError{
                    moduleName = packaging.ModuleName{"hydra.foo"},
                    name = model.Name{"hydra.foo.aaa"}}}],
              warnings = []⟨error.packaging.InvalidModuleError⟩}⟨error.packaging.InvalidModuleError⟩)))
      "]"))
```

#### maxErrors bound: only first rule collected when maxErrors=1

```
actual: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
          (validation.ValidationResult/errors⟨error.packaging.InvalidModuleError⟩
            (validate.packaging.module
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩
                    [
                      model.Name{"hydra.core.error.packaging.InvalidModuleError.missingDocumentation"},
                      model.Name{"hydra.core.error.packaging.InvalidModuleError.duplicateDefinitionName"}],
                warningRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                maxErrors = 1:int32,
                maxWarnings = 5:int32}
              validation.ValidationResult{
                errors = []⟨error.packaging.InvalidModuleError⟩,
                warnings = []⟨error.packaging.InvalidModuleError⟩}⟨error.packaging.InvalidModuleError⟩
              packaging.Module{
                name = packaging.ModuleName{"hydra.foo"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.foo",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}},
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}}]}))))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λw:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError w)
          (validation.ValidationResult/warnings⟨error.packaging.InvalidModuleError⟩
            (validate.packaging.module
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩
                    [
                      model.Name{"hydra.core.error.packaging.InvalidModuleError.missingDocumentation"},
                      model.Name{"hydra.core.error.packaging.InvalidModuleError.duplicateDefinitionName"}],
                warningRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                maxErrors = 1:int32,
                maxWarnings = 5:int32}
              validation.ValidationResult{
                errors = []⟨error.packaging.InvalidModuleError⟩,
                warnings = []⟨error.packaging.InvalidModuleError⟩}⟨error.packaging.InvalidModuleError⟩
              packaging.Module{
                name = packaging.ModuleName{"hydra.foo"},
                metadata = given packaging.EntityMetadata{
                    description = given "Test module hydra.foo",
                    comments = []⟨string⟩,
                    seeAlso = []⟨packaging.EntityReference⟩,
                    lifecycle = none⟨packaging.LifecycleInfo⟩,
                    provisions = []⟨packaging.Provision⟩},
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}},
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"hydra.foo.aaa"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{literal = model.Literal{string = "value"}}}}]}))))
      "]"))
expected: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λe:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError e)
          (validation.ValidationResult/errors⟨error.packaging.InvalidModuleError⟩
            validation.ValidationResult{
              errors = [
                error.packaging.InvalidModuleError{
                  missingDocumentation = error.packaging.MissingDocumentationError{
                    moduleName = packaging.ModuleName{"hydra.foo"},
                    name = model.Name{"hydra.foo.aaa"}}}],
              warnings = []⟨error.packaging.InvalidModuleError⟩}⟨error.packaging.InvalidModuleError⟩)))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.packaging.InvalidModuleError⟩⟨string⟩
          (λw:error.packaging.InvalidModuleError. print.error.packaging.invalidModuleError w)
          (validation.ValidationResult/warnings⟨error.packaging.InvalidModuleError⟩
            validation.ValidationResult{
              errors = [
                error.packaging.InvalidModuleError{
                  missingDocumentation = error.packaging.MissingDocumentationError{
                    moduleName = packaging.ModuleName{"hydra.foo"},
                    name = model.Name{"hydra.foo.aaa"}}}],
              warnings = []⟨error.packaging.InvalidModuleError⟩}⟨error.packaging.InvalidModuleError⟩)))
      "]"))
```
