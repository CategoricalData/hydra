<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / destructuring sugar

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

### destructuring sugar

#### pair let: let (x,y) := e in x + y

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "let (x, y) := e in x + y")
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"_hydra_destructure_pair"},
          term = model.Term{variable = model.Name{"e"}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.pairs.first"}},
              argument = model.Term{
                variable = model.Name{"_hydra_destructure_pair"}}}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.pairs.second"}},
              argument = model.Term{
                variable = model.Name{"_hydra_destructure_pair"}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.math.add"}},
              argument = model.Term{
                variable = model.Name{"x"}}}},
          argument = model.Term{
            variable = model.Name{"y"}}}}}}
```

#### pair lambda: λ(x,y). x

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "λ(x, y). x")
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"_hydra_destructure_arg"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"_hydra_destructure_pair"},
              term = model.Term{variable = model.Name{"_hydra_destructure_arg"}},
              typeScheme = none⟨model.TypeScheme⟩},
            model.Binding{
              name = model.Name{"x"},
              term = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.pairs.first"}},
                  argument = model.Term{
                    variable = model.Name{"_hydra_destructure_pair"}}}},
              typeScheme = none⟨model.TypeScheme⟩},
            model.Binding{
              name = model.Name{"y"},
              term = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.pairs.second"}},
                  argument = model.Term{
                    variable = model.Name{"_hydra_destructure_pair"}}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{variable = model.Name{"x"}}}}}}
```

#### typed-record let: let Person{firstName, lastName} := e in firstName

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "let example.Person{firstName, lastName} := e in firstName")
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"_hydra_destructure_record"},
          term = model.Term{variable = model.Name{"e"}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"firstName"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                project = model.Projection{
                  typeName = model.Name{"example.Person"},
                  fieldName = model.Name{"firstName"}}},
              argument = model.Term{
                variable = model.Name{"_hydra_destructure_record"}}}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"lastName"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                project = model.Projection{
                  typeName = model.Name{"example.Person"},
                  fieldName = model.Name{"lastName"}}},
              argument = model.Term{
                variable = model.Name{"_hydra_destructure_record"}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"firstName"}}}}
```

#### typed-record lambda: λPoint{x, y}. x

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "λexample.Point{x, y}. x")
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"_hydra_destructure_arg"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"_hydra_destructure_record"},
              term = model.Term{variable = model.Name{"_hydra_destructure_arg"}},
              typeScheme = none⟨model.TypeScheme⟩},
            model.Binding{
              name = model.Name{"x"},
              term = model.Term{
                application = model.Application{
                  function = model.Term{
                    project = model.Projection{
                      typeName = model.Name{"example.Point"},
                      fieldName = model.Name{"x"}}},
                  argument = model.Term{
                    variable = model.Name{"_hydra_destructure_record"}}}},
              typeScheme = none⟨model.TypeScheme⟩},
            model.Binding{
              name = model.Name{"y"},
              term = model.Term{
                application = model.Application{
                  function = model.Term{
                    project = model.Projection{
                      typeName = model.Name{"example.Point"},
                      fieldName = model.Name{"y"}}},
                  argument = model.Term{
                    variable = model.Name{"_hydra_destructure_record"}}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{variable = model.Name{"x"}}}}}}
```
