<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.lists

Generated from the kernel test module `hydra.core.test.lib.lists` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/lists.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.reduction as reduction
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
```

## hydra.core.lib.lists primitives

### apply

#### sequentialComposition

##### string transformations

**Provisions**: `model.Name{"hydra.core.lib.lists.apply.sequentialComposition"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.apply"}},
            argument = model.Term{
              list = [
                model.Term{variable = model.Name{"hydra.core.lib.strings.toUpper"}},
                model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{string = "One"}},
            model.Term{literal = model.Literal{string = "Two"}},
            model.Term{literal = model.Literal{string = "Three"}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "ONE"}},
      model.Term{literal = model.Literal{string = "TWO"}},
      model.Term{literal = model.Literal{string = "THREE"}},
      model.Term{literal = model.Literal{string = "one"}},
      model.Term{literal = model.Literal{string = "two"}},
      model.Term{literal = model.Literal{string = "three"}}]}
```

#### identityCases

##### empty input list

**Provisions**: `model.Name{"hydra.core.lib.lists.apply.identityCases"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.apply"}},
            argument = model.Term{
              list = [model.Term{variable = model.Name{"hydra.core.lib.strings.toUpper"}}]}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

##### single function

**Provisions**: `model.Name{"hydra.core.lib.lists.apply.identityCases"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.apply"}},
            argument = model.Term{
              list = [model.Term{variable = model.Name{"hydra.core.lib.strings.toUpper"}}]}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "hello"}}]}}})
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "HELLO"}}]}
```

##### single input

**Provisions**: `model.Name{"hydra.core.lib.lists.apply.identityCases"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.apply"}},
            argument = model.Term{
              list = [
                model.Term{variable = model.Name{"hydra.core.lib.strings.toUpper"}},
                model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}}]}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "Test"}}]}}})
expected: print.model.term
  model.Term{
    list = [model.Term{literal = model.Literal{string = "TEST"}}, model.Term{literal = model.Literal{string = "test"}}]}
```

### bind

#### flatMapsOverElements

##### negation function

**Provisions**: `model.Name{"hydra.core.lib.lists.bind.flatMapsOverElements"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.bind"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}}},
        argument = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.singleton"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.negate"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}}}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -4:int32}}}]}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.bind.flatMapsOverElements"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.bind"}},
            argument = model.Term{
              list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}}},
        argument = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.singleton"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.negate"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}}}}}})
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -5:int32}}}]}
```

##### duplicate elements

**Provisions**: `model.Name{"hydra.core.lib.lists.bind.flatMapsOverElements"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.bind"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}},
        argument = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.singleton"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.negate"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}}}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -2:int32}}}]}
```

#### emptyInput

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.bind.emptyInput"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.bind"}},
            argument = model.Term{
              list = []⟨model.Term⟩}}},
        argument = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.singleton"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.negate"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}}}}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

### compose

#### composes two list-returning functions

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.compose"}},
                argument = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      list = [
                        model.Term{variable = model.Name{"x"}},
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.mul"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 10:int32}}}}}]}}}}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  list = [
                    model.Term{variable = model.Name{"y"}},
                    model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.math.add"}},
                            argument = model.Term{
                              variable = model.Name{"y"}}}},
                        argument = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 1:int32}}}}}]}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 31:int32}}}]}
```

#### first arrow returns an empty list

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.compose"}},
                argument = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"_"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      list = []⟨model.Term⟩}}}}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  list = [model.Term{variable = model.Name{"y"}}]}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 0:int32}}}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

### concat

#### flattensPreservingOrder

##### multiple non-empty lists

**Provisions**: `model.Name{"hydra.core.lib.lists.concat.flattensPreservingOrder"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.concat"}},
        argument = model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]},
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 8:int32}}}]}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 8:int32}}}]}
```

##### empty lists included

**Provisions**: `model.Name{"hydra.core.lib.lists.concat.flattensPreservingOrder"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.concat"}},
        argument = model.Term{
          list = [
            model.Term{list = []⟨model.Term⟩},
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
            model.Term{list = []⟨model.Term⟩},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

##### single list

**Provisions**: `model.Name{"hydra.core.lib.lists.concat.flattensPreservingOrder"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.concat"}},
        argument = model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

#### emptyInputs

##### all empty lists

**Provisions**: `model.Name{"hydra.core.lib.lists.concat.emptyInputs"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.concat"}},
        argument = model.Term{
          list = [model.Term{list = []⟨model.Term⟩}, model.Term{list = []⟨model.Term⟩}, model.Term{list = []⟨model.Term⟩}]}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

##### empty list of lists

**Provisions**: `model.Name{"hydra.core.lib.lists.concat.emptyInputs"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.concat"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

### concat2

#### appendsPreservingOrder

##### two non-empty lists

**Provisions**: `model.Name{"hydra.core.lib.lists.concat2.appendsPreservingOrder"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.concat2"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}
```

##### single elements

**Provisions**: `model.Name{"hydra.core.lib.lists.concat2.appendsPreservingOrder"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.concat2"}},
            argument = model.Term{
              list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

##### string lists

**Provisions**: `model.Name{"hydra.core.lib.lists.concat2.appendsPreservingOrder"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.concat2"}},
            argument = model.Term{
              list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "c"}}, model.Term{literal = model.Literal{string = "d"}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "a"}},
      model.Term{literal = model.Literal{string = "b"}},
      model.Term{literal = model.Literal{string = "c"}},
      model.Term{literal = model.Literal{string = "d"}}]}
```

#### identityOnEmpty

##### first list empty

**Provisions**: `model.Name{"hydra.core.lib.lists.concat2.identityOnEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.concat2"}},
            argument = model.Term{
              list = []⟨model.Term⟩}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

##### second list empty

**Provisions**: `model.Name{"hydra.core.lib.lists.concat2.identityOnEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.concat2"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

##### both lists empty

**Provisions**: `model.Name{"hydra.core.lib.lists.concat2.identityOnEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.concat2"}},
            argument = model.Term{
              list = []⟨model.Term⟩}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

### prependsElement

#### cons to non-empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.cons.prependsElement"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.cons"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

#### cons to empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.cons.prependsElement"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.cons"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

#### cons negative number

**Provisions**: `model.Name{"hydra.core.lib.lists.cons.prependsElement"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.cons"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = -1:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

#### cons string

**Provisions**: `model.Name{"hydra.core.lib.lists.cons.prependsElement"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.cons"}},
            argument = model.Term{
              literal = model.Literal{
                string = "hello"}}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "world"}}]}}})
expected: print.model.term
  model.Term{
    list = [model.Term{literal = model.Literal{string = "hello"}}, model.Term{literal = model.Literal{string = "world"}}]}
```

### drop

#### dropsFromFront

##### drop from beginning

**Provisions**: `model.Name{"hydra.core.lib.lists.drop.dropsFromFront"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.drop"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 2:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}
```

##### drop all elements

**Provisions**: `model.Name{"hydra.core.lib.lists.drop.dropsFromFront"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.drop"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

##### drop more than length

**Provisions**: `model.Name{"hydra.core.lib.lists.drop.dropsFromFront"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.drop"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

##### drop from empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.drop.dropsFromFront"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.drop"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

#### nonPositiveIsIdentity

##### drop zero elements

**Provisions**: `model.Name{"hydra.core.lib.lists.drop.nonPositiveIsIdentity"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.drop"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

##### drop negative amount

**Provisions**: `model.Name{"hydra.core.lib.lists.drop.nonPositiveIsIdentity"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.drop"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = -1:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

### dropsLeadingMatches

#### drop while less than 3

**Provisions**: `model.Name{"hydra.core.lib.lists.dropWhile.dropsLeadingMatches"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.dropWhile"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.lt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 3:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

#### drop all elements

**Provisions**: `model.Name{"hydra.core.lib.lists.dropWhile.dropsLeadingMatches"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.dropWhile"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.lt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 10:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

#### drop no elements

**Provisions**: `model.Name{"hydra.core.lib.lists.dropWhile.dropsLeadingMatches"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.dropWhile"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.lt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 0:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

#### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.dropWhile.dropsLeadingMatches"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.dropWhile"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.lt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 5:int32}}}}}}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

### elem

#### testsSetMembership

##### element present

**Provisions**: `model.Name{"hydra.core.lib.lists.member.testsSetMembership"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.member"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 2:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### single element present

**Provisions**: `model.Name{"hydra.core.lib.lists.member.testsSetMembership"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.member"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### duplicate elements

**Provisions**: `model.Name{"hydra.core.lib.lists.member.testsSetMembership"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.member"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 2:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### string element present

**Provisions**: `model.Name{"hydra.core.lib.lists.member.testsSetMembership"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.member"}},
            argument = model.Term{
              literal = model.Literal{
                string = "hello"}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{string = "world"}},
            model.Term{literal = model.Literal{string = "hello"}},
            model.Term{literal = model.Literal{string = "test"}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### falseWhenAbsentOrEmpty

##### element not present

**Provisions**: `model.Name{"hydra.core.lib.lists.member.falseWhenAbsentOrEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.member"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 4:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.member.falseWhenAbsentOrEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.member"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### single element not present

**Provisions**: `model.Name{"hydra.core.lib.lists.member.falseWhenAbsentOrEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.member"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 2:int32}}}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### string element not present

**Provisions**: `model.Name{"hydra.core.lib.lists.member.falseWhenAbsentOrEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.member"}},
            argument = model.Term{
              literal = model.Literal{
                string = "missing"}}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "world"}}, model.Term{literal = model.Literal{string = "hello"}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

### filter

#### keepsMatchingElements

##### filter positive numbers

**Provisions**: `model.Name{"hydra.core.lib.lists.filter.keepsMatchingElements"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.filter"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.gt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 0:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}
```

##### filter all elements

**Provisions**: `model.Name{"hydra.core.lib.lists.filter.keepsMatchingElements"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.filter"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.lt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 10:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

##### filter no elements

**Provisions**: `model.Name{"hydra.core.lib.lists.filter.keepsMatchingElements"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.filter"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.gt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 10:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

#### emptyInput

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.filter.emptyInput"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.filter"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.gt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 0:int32}}}}}}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

### find

#### returnsFirstMatch

##### find existing element

**Provisions**: `model.Name{"hydra.core.lib.lists.find.returnsFirstMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.find"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.gt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 3:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}}
```

##### find first matching

**Provisions**: `model.Name{"hydra.core.lib.lists.find.returnsFirstMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.find"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.gt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 0:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}
```

##### find single element

**Provisions**: `model.Name{"hydra.core.lib.lists.find.returnsFirstMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.find"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.equality.equal"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 42:int32}}}}}}}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}}
```

#### noneWhenNoMatchOrEmpty

##### find no match

**Provisions**: `model.Name{"hydra.core.lib.lists.find.noneWhenNoMatchOrEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.find"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.gt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 10:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### find in empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.find.noneWhenNoMatchOrEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.find"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.gt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 0:int32}}}}}}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### foldList

#### branches the accumulator at each element

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.foldList"}},
                argument = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"acc"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          list = [
                            model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.math.add"}},
                                    argument = model.Term{
                                      variable = model.Name{"acc"}}}},
                                argument = model.Term{variable = model.Name{"x"}}}},
                            model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.math.sub"}},
                                    argument = model.Term{
                                      variable = model.Name{"acc"}}}},
                                argument = model.Term{variable = model.Name{"x"}}}}]}}}}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -3:int32}}}]}
```

#### empty list yields the singleton initial accumulator

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.foldList"}},
                argument = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"acc"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          list = [
                            model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.math.add"}},
                                    argument = model.Term{
                                      variable = model.Name{"acc"}}}},
                                argument = model.Term{variable = model.Name{"x"}}}},
                            model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.math.sub"}},
                                    argument = model.Term{
                                      variable = model.Name{"acc"}}}},
                                argument = model.Term{variable = model.Name{"x"}}}}]}}}}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 10:int32}}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}]}
```

### foldl

#### appliesLeftAssociatively

##### sum with addition

**Provisions**: `model.Name{"hydra.core.lib.lists.foldl.appliesLeftAssociatively"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.foldl"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}
```

##### product with multiplication

**Provisions**: `model.Name{"hydra.core.lib.lists.foldl.appliesLeftAssociatively"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.foldl"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.mul"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 24:int32}}}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.foldl.appliesLeftAssociatively"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.foldl"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 10:int32}}}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 15:int32}}}
```

##### subtraction fold

**Provisions**: `model.Name{"hydra.core.lib.lists.foldl.appliesLeftAssociatively"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.foldl"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.sub"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 10:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}
```

#### emptyListReturnsAccumulator

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.foldl.emptyListReturnsAccumulator"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.foldl"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}
```

### foldr

#### appliesRightAssociatively

##### subtraction fold right

**Provisions**: `model.Name{"hydra.core.lib.lists.foldr.appliesRightAssociatively"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.foldr"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.sub"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.foldr.appliesRightAssociatively"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.foldr"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 10:int32}}}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 15:int32}}}
```

##### sum with addition

**Provisions**: `model.Name{"hydra.core.lib.lists.foldr.appliesRightAssociatively"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.foldr"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}
```

##### subtraction vs foldl

**Provisions**: `model.Name{"hydra.core.lib.lists.foldr.appliesRightAssociatively"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.foldr"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.sub"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 10:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -8:int32}}}
```

#### emptyListReturnsAccumulator

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.foldr.emptyListReturnsAccumulator"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.foldr"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}
```

### group

#### groupsConsecutiveDuplicates

##### consecutive duplicates

**Provisions**: `model.Name{"hydra.core.lib.lists.group.groupsConsecutiveDuplicates"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.group"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]},
      model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
      model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
      model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]}
```

##### no duplicates

**Provisions**: `model.Name{"hydra.core.lib.lists.group.groupsConsecutiveDuplicates"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.group"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]},
      model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
      model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}
```

##### all same

**Provisions**: `model.Name{"hydra.core.lib.lists.group.groupsConsecutiveDuplicates"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.group"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.group.groupsConsecutiveDuplicates"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.group"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]}
```

#### emptyInput

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.group.emptyInput"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.group"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

### intercalate

#### insertsSeparatorBetweenLists

##### double zero separator

**Provisions**: `model.Name{"hydra.core.lib.lists.join.insertsSeparatorBetweenLists"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.join"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]},
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 8:int32}}}]}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 8:int32}}}]}
```

##### empty separator

**Provisions**: `model.Name{"hydra.core.lib.lists.join.insertsSeparatorBetweenLists"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.join"}},
            argument = model.Term{
              list = []⟨model.Term⟩}}},
        argument = model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}
```

##### single element separator

**Provisions**: `model.Name{"hydra.core.lib.lists.join.insertsSeparatorBetweenLists"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.join"}},
            argument = model.Term{
              list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 99:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 99:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 99:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

##### single list

**Provisions**: `model.Name{"hydra.core.lib.lists.join.insertsSeparatorBetweenLists"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.join"}},
            argument = model.Term{
              list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

##### lists with empty lists

**Provisions**: `model.Name{"hydra.core.lib.lists.join.insertsSeparatorBetweenLists"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.join"}},
            argument = model.Term{
              list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{list = []⟨model.Term⟩},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]},
            model.Term{list = []⟨model.Term⟩}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]}
```

#### emptyListOfLists

##### empty list of lists

**Provisions**: `model.Name{"hydra.core.lib.lists.join.emptyListOfLists"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.join"}},
            argument = model.Term{
              list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

### intersperse

#### insertsElementBetweenItems

##### string interspersion

**Provisions**: `model.Name{"hydra.core.lib.lists.intersperse.insertsElementBetweenItems"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.intersperse"}},
            argument = model.Term{
              literal = model.Literal{
                string = "and"}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{string = "one"}},
            model.Term{literal = model.Literal{string = "two"}},
            model.Term{literal = model.Literal{string = "three"}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "one"}},
      model.Term{literal = model.Literal{string = "and"}},
      model.Term{literal = model.Literal{string = "two"}},
      model.Term{literal = model.Literal{string = "and"}},
      model.Term{literal = model.Literal{string = "three"}}]}
```

##### two elements

**Provisions**: `model.Name{"hydra.core.lib.lists.intersperse.insertsElementBetweenItems"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.intersperse"}},
            argument = model.Term{
              literal = model.Literal{
                string = "+"}}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "a"}},
      model.Term{literal = model.Literal{string = "+"}},
      model.Term{literal = model.Literal{string = "b"}}]}
```

##### number interspersion

**Provisions**: `model.Name{"hydra.core.lib.lists.intersperse.insertsElementBetweenItems"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.intersperse"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

#### noInsertionBelowTwoElements

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.intersperse.noInsertionBelowTwoElements"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.intersperse"}},
            argument = model.Term{
              literal = model.Literal{
                string = "x"}}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "only"}}]}}})
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "only"}}]}
```

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.intersperse.noInsertionBelowTwoElements"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.intersperse"}},
            argument = model.Term{
              literal = model.Literal{
                string = "x"}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

### countsElements

#### three elements

**Provisions**: `model.Name{"hydra.core.lib.lists.length.countsElements"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.length"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}
```

#### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.length.countsElements"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.length"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}
```

#### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.length.countsElements"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.length"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}
```

#### many elements

**Provisions**: `model.Name{"hydra.core.lib.lists.length.countsElements"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.length"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 8:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 9:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}
```

#### string list

**Provisions**: `model.Name{"hydra.core.lib.lists.length.countsElements"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.length"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{string = "c"}}]}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}
```

### map

#### appliesFunctionElementwise

##### string to uppercase

**Provisions**: `model.Name{"hydra.core.lib.lists.map.appliesFunctionElementwise"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.map"}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.strings.toUpper"}}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "one"}}, model.Term{literal = model.Literal{string = "two"}}]}}})
expected: print.model.term
  model.Term{
    list = [model.Term{literal = model.Literal{string = "ONE"}}, model.Term{literal = model.Literal{string = "TWO"}}]}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.map.appliesFunctionElementwise"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.map"}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.strings.toUpper"}}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "hello"}}]}}})
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "HELLO"}}]}
```

##### number negation

**Provisions**: `model.Name{"hydra.core.lib.lists.map.appliesFunctionElementwise"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.map"}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.math.negate"}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -3:int32}}}]}
```

#### identityAndEmptyCases

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.map.identityAndEmptyCases"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.map"}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.strings.toUpper"}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

##### identity function

**Provisions**: `model.Name{"hydra.core.lib.lists.map.identityAndEmptyCases"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.map"}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.functions.identity"}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

### mapList

#### two elements, two choices each

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.mapList"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.equality.equal"}},
                                    argument = model.Term{
                                      variable = model.Name{"x"}}}},
                                argument = model.Term{
                                  literal = model.Literal{
                                    integer = model.IntegerValue{
                                      int32 = 0:int32}}}}}}},
                        argument = model.Term{
                          list = []⟨model.Term⟩}}},
                    argument = model.Term{
                      list = [
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 10:int32}}}}},
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 11:int32}}}}}]}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 11:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 12:int32}}}]},
      model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 11:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 13:int32}}}]},
      model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 12:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 12:int32}}}]},
      model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 12:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 13:int32}}}]}]}
```

#### an element with no choices yields no combinations

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.mapList"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.equality.equal"}},
                                    argument = model.Term{
                                      variable = model.Name{"x"}}}},
                                argument = model.Term{
                                  literal = model.Literal{
                                    integer = model.IntegerValue{
                                      int32 = 0:int32}}}}}}},
                        argument = model.Term{
                          list = []⟨model.Term⟩}}},
                    argument = model.Term{
                      list = [
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 10:int32}}}}},
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 11:int32}}}}}]}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

#### empty input yields the single empty combination

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.mapList"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.equality.equal"}},
                                    argument = model.Term{
                                      variable = model.Name{"x"}}}},
                                argument = model.Term{
                                  literal = model.Literal{
                                    integer = model.IntegerValue{
                                      int32 = 0:int32}}}}}}},
                        argument = model.Term{
                          list = []⟨model.Term⟩}}},
                    argument = model.Term{
                      list = [
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 10:int32}}}}},
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 11:int32}}}}}]}}}}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = [model.Term{list = []⟨model.Term⟩}]}
```

### mapOptional

#### present value with choices

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.mapOptional"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.equality.equal"}},
                                    argument = model.Term{
                                      variable = model.Name{"x"}}}},
                                argument = model.Term{
                                  literal = model.Literal{
                                    integer = model.IntegerValue{
                                      int32 = 0:int32}}}}}}},
                        argument = model.Term{
                          list = []⟨model.Term⟩}}},
                    argument = model.Term{
                      list = [
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 30:int32}}}}},
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 31:int32}}}}}]}}}}}}},
        argument = model.Term{
          optional = given model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 33:int32}}}},
      model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 34:int32}}}}]}
```

#### present value with no choices

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.mapOptional"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.equality.equal"}},
                                    argument = model.Term{
                                      variable = model.Name{"x"}}}},
                                argument = model.Term{
                                  literal = model.Literal{
                                    integer = model.IntegerValue{
                                      int32 = 0:int32}}}}}}},
                        argument = model.Term{
                          list = []⟨model.Term⟩}}},
                    argument = model.Term{
                      list = [
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 30:int32}}}}},
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 31:int32}}}}}]}}}}}}},
        argument = model.Term{
          optional = given model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

#### none yields a single-element list containing none

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.mapOptional"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.equality.equal"}},
                                    argument = model.Term{
                                      variable = model.Name{"x"}}}},
                                argument = model.Term{
                                  literal = model.Literal{
                                    integer = model.IntegerValue{
                                      int32 = 0:int32}}}}}}},
                        argument = model.Term{
                          list = []⟨model.Term⟩}}},
                    argument = model.Term{
                      list = [
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 30:int32}}}}},
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 31:int32}}}}}]}}}}}}},
        argument = model.Term{optional = none⟨model.Term⟩}}})
expected: print.model.term model.Term{list = [model.Term{optional = none⟨model.Term⟩}]}
```

### mapSet

#### two elements, two choices each

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.mapSet"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.equality.equal"}},
                                    argument = model.Term{
                                      variable = model.Name{"x"}}}},
                                argument = model.Term{
                                  literal = model.Literal{
                                    integer = model.IntegerValue{
                                      int32 = 0:int32}}}}}}},
                        argument = model.Term{
                          list = []⟨model.Term⟩}}},
                    argument = model.Term{
                      list = [
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 11:int32}}}}},
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 21:int32}}}}}]}}}}}}},
        argument = model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        set = set{
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 12:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 13:int32}}}}},
      model.Term{
        set = set{
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 12:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 23:int32}}}}},
      model.Term{
        set = set{
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 13:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 22:int32}}}}},
      model.Term{
        set = set{
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 22:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 23:int32}}}}}]}
```

#### an element with no choices yields no combinations

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.mapSet"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.equality.equal"}},
                                    argument = model.Term{
                                      variable = model.Name{"x"}}}},
                                argument = model.Term{
                                  literal = model.Literal{
                                    integer = model.IntegerValue{
                                      int32 = 0:int32}}}}}}},
                        argument = model.Term{
                          list = []⟨model.Term⟩}}},
                    argument = model.Term{
                      list = [
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 11:int32}}}}},
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 21:int32}}}}}]}}}}}}},
        argument = model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

#### empty input yields the single empty combination

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.mapSet"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.equality.equal"}},
                                    argument = model.Term{
                                      variable = model.Name{"x"}}}},
                                argument = model.Term{
                                  literal = model.Literal{
                                    integer = model.IntegerValue{
                                      int32 = 0:int32}}}}}}},
                        argument = model.Term{
                          list = []⟨model.Term⟩}}},
                    argument = model.Term{
                      list = [
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 11:int32}}}}},
                        model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 21:int32}}}}}]}}}}}}},
        argument = model.Term{set = set{}⟨model.Term⟩}}})
expected: print.model.term model.Term{list = [model.Term{set = set{}⟨model.Term⟩}]}
```

### maybeAt

#### returnsElementAtIndex

##### valid index

**Provisions**: `model.Name{"hydra.core.lib.lists.at.returnsElementAtIndex"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.at"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}]}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}
```

##### first element

**Provisions**: `model.Name{"hydra.core.lib.lists.at.returnsElementAtIndex"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.at"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}]}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}}
```

##### last element

**Provisions**: `model.Name{"hydra.core.lib.lists.at.returnsElementAtIndex"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.at"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 2:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}]}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}
```

#### noneWhenOutOfRange

##### out of bounds

**Provisions**: `model.Name{"hydra.core.lib.lists.at.noneWhenOutOfRange"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.at"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}]}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### negative index

**Provisions**: `model.Name{"hydra.core.lib.lists.at.noneWhenOutOfRange"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.at"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = -1:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}]}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.at.noneWhenOutOfRange"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.at"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### maybeHead

#### returnsFirstElement

##### non-empty int list

**Provisions**: `model.Name{"hydra.core.lib.lists.head.returnsFirstElement"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.head"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.head.returnsFirstElement"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.head"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}}
```

##### non-empty string list

**Provisions**: `model.Name{"hydra.core.lib.lists.head.returnsFirstElement"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.head"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "hello"}}, model.Term{literal = model.Literal{string = "world"}}]}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = "hello"}}}
```

#### noneWhenEmpty

##### empty int list

**Provisions**: `model.Name{"hydra.core.lib.lists.head.noneWhenEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.head"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### empty string list

**Provisions**: `model.Name{"hydra.core.lib.lists.head.noneWhenEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.head"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### maybeInit

#### returnsAllButLast

##### three elements

**Provisions**: `model.Name{"hydra.core.lib.lists.init.returnsAllButLast"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.init"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.init.returnsAllButLast"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.init"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}}})
expected: print.model.term model.Term{optional = given model.Term{list = []⟨model.Term⟩}}
```

##### string list

**Provisions**: `model.Name{"hydra.core.lib.lists.init.returnsAllButLast"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.init"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{string = "c"}}]}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]}}
```

#### noneWhenEmpty

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.init.noneWhenEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.init"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### maybeLast

#### returnsLastElement

##### three elements

**Provisions**: `model.Name{"hydra.core.lib.lists.last.returnsLastElement"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.last"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.last.returnsLastElement"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.last"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}}
```

##### string list

**Provisions**: `model.Name{"hydra.core.lib.lists.last.returnsLastElement"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.last"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "hello"}}, model.Term{literal = model.Literal{string = "world"}}]}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = "world"}}}
```

#### noneWhenEmpty

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.last.noneWhenEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.last"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### maybeTail

#### returnsAllButFirst

##### three elements

**Provisions**: `model.Name{"hydra.core.lib.lists.tail.returnsAllButFirst"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.tail"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.tail.returnsAllButFirst"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.tail"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}}})
expected: print.model.term model.Term{optional = given model.Term{list = []⟨model.Term⟩}}
```

##### string list

**Provisions**: `model.Name{"hydra.core.lib.lists.tail.returnsAllButFirst"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.tail"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{string = "c"}}]}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        list = [model.Term{literal = model.Literal{string = "b"}}, model.Term{literal = model.Literal{string = "c"}}]}}
```

#### noneWhenEmpty

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.tail.noneWhenEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.tail"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### nub

#### removesDuplicatesPreservingFirstOccurrence

##### remove duplicates

**Provisions**: `model.Name{"hydra.core.lib.lists.distinct.removesDuplicatesPreservingFirstOccurrence"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.distinct"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}
```

##### no duplicates

**Provisions**: `model.Name{"hydra.core.lib.lists.distinct.removesDuplicatesPreservingFirstOccurrence"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.distinct"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

##### all duplicates

**Provisions**: `model.Name{"hydra.core.lib.lists.distinct.removesDuplicatesPreservingFirstOccurrence"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.distinct"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.distinct.removesDuplicatesPreservingFirstOccurrence"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.distinct"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

##### string duplicates

**Provisions**: `model.Name{"hydra.core.lib.lists.distinct.removesDuplicatesPreservingFirstOccurrence"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.distinct"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "c"}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "a"}},
      model.Term{literal = model.Literal{string = "b"}},
      model.Term{literal = model.Literal{string = "c"}}]}
```

#### emptyInput

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.distinct.emptyInput"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.distinct"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

### testsZeroLength

#### empty int list

**Provisions**: `model.Name{"hydra.core.lib.lists.isEmpty.testsZeroLength"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.isEmpty"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.isEmpty.testsZeroLength"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.isEmpty"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### multiple elements

**Provisions**: `model.Name{"hydra.core.lib.lists.isEmpty.testsZeroLength"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.isEmpty"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### empty string list

**Provisions**: `model.Name{"hydra.core.lib.lists.isEmpty.testsZeroLength"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.isEmpty"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### non-empty string list

**Provisions**: `model.Name{"hydra.core.lib.lists.isEmpty.testsZeroLength"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.isEmpty"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

### partition

#### splitsBySatisfaction

##### partition greater than 3

**Provisions**: `model.Name{"hydra.core.lib.lists.partition.splitsBySatisfaction"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.partition"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.gt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 3:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]}}})
expected: print.model.term
  model.Term{
    pair = (
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]})⟨model.Term⟩⟨model.Term⟩}
```

##### partition even numbers

**Provisions**: `model.Name{"hydra.core.lib.lists.partition.splitsBySatisfaction"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.partition"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.even"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]}}})
expected: print.model.term
  model.Term{
    pair = (
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]})⟨model.Term⟩⟨model.Term⟩}
```

#### boundaryCases

##### partition all elements

**Provisions**: `model.Name{"hydra.core.lib.lists.partition.boundaryCases"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.partition"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.lt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 10:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    pair = (
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
        model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩}
```

##### partition no elements

**Provisions**: `model.Name{"hydra.core.lib.lists.partition.boundaryCases"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.partition"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.gt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 10:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    pair = (
        model.Term{list = []⟨model.Term⟩},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]})⟨model.Term⟩⟨model.Term⟩}
```

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.partition.boundaryCases"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.partition"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.lt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 5:int32}}}}}}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term
  model.Term{pair = (model.Term{list = []⟨model.Term⟩}, model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩}
```

### repeatsValueNTimes

#### replicate three times

**Provisions**: `model.Name{"hydra.core.lib.lists.replicate.repeatsValueNTimes"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.replicate"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}
```

#### replicate zero times

**Provisions**: `model.Name{"hydra.core.lib.lists.replicate.repeatsValueNTimes"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.replicate"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 1:int32}}}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

#### replicate once

**Provisions**: `model.Name{"hydra.core.lib.lists.replicate.repeatsValueNTimes"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.replicate"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 99:int32}}}}})
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 99:int32}}}]}
```

#### replicate string

**Provisions**: `model.Name{"hydra.core.lib.lists.replicate.repeatsValueNTimes"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.replicate"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 2:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term
  model.Term{
    list = [model.Term{literal = model.Literal{string = "hello"}}, model.Term{literal = model.Literal{string = "hello"}}]}
```

### reversesElementOrder

#### multiple elements

**Provisions**: `model.Name{"hydra.core.lib.lists.reverse.reversesElementOrder"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.reverse"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

#### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.reverse.reversesElementOrder"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.reverse"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

#### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.reverse.reversesElementOrder"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.reverse"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

#### two elements

**Provisions**: `model.Name{"hydra.core.lib.lists.reverse.reversesElementOrder"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.reverse"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

#### string list

**Provisions**: `model.Name{"hydra.core.lib.lists.reverse.reversesElementOrder"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.reverse"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{string = "c"}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "c"}},
      model.Term{literal = model.Literal{string = "b"}},
      model.Term{literal = model.Literal{string = "a"}}]}
```

### wrapsOneElement

#### number element

**Provisions**: `model.Name{"hydra.core.lib.lists.singleton.wrapsOneElement"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.singleton"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}
```

#### negative number

**Provisions**: `model.Name{"hydra.core.lib.lists.singleton.wrapsOneElement"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.singleton"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = -1:int32}}}}})
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}}]}
```

#### zero

**Provisions**: `model.Name{"hydra.core.lib.lists.singleton.wrapsOneElement"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.singleton"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 0:int32}}}}})
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]}
```

#### string element

**Provisions**: `model.Name{"hydra.core.lib.lists.singleton.wrapsOneElement"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.singleton"}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "hello"}}]}
```

### ordersAscending

#### unsorted numbers

**Provisions**: `model.Name{"hydra.core.lib.lists.sort.ordersAscending"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.sort"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}
```

#### already sorted

**Provisions**: `model.Name{"hydra.core.lib.lists.sort.ordersAscending"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.sort"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

#### reverse sorted

**Provisions**: `model.Name{"hydra.core.lib.lists.sort.ordersAscending"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.sort"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

#### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.sort.ordersAscending"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.sort"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

#### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.sort.ordersAscending"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.sort"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

#### duplicates

**Provisions**: `model.Name{"hydra.core.lib.lists.sort.ordersAscending"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.sort"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

#### string sort

**Provisions**: `model.Name{"hydra.core.lib.lists.sort.ordersAscending"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.sort"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{string = "zebra"}},
            model.Term{literal = model.Literal{string = "apple"}},
            model.Term{literal = model.Literal{string = "banana"}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "apple"}},
      model.Term{literal = model.Literal{string = "banana"}},
      model.Term{literal = model.Literal{string = "zebra"}}]}
```

### sortOn

#### ordersByKeyFunction

##### sort by string length

**Provisions**: `model.Name{"hydra.core.lib.lists.sortBy.ordersByKeyFunction"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.sortBy"}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.strings.length"}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{string = "hello"}},
            model.Term{literal = model.Literal{string = "hi"}},
            model.Term{literal = model.Literal{string = "world"}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "hi"}},
      model.Term{literal = model.Literal{string = "hello"}},
      model.Term{literal = model.Literal{string = "world"}}]}
```

##### sort by negation

**Provisions**: `model.Name{"hydra.core.lib.lists.sortBy.ordersByKeyFunction"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.sortBy"}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.math.negate"}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

##### sort by absolute value

**Provisions**: `model.Name{"hydra.core.lib.lists.sortBy.ordersByKeyFunction"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.sortBy"}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.math.abs"}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -3:int32}}}]}
```

#### boundaryInputs

##### empty string list

**Provisions**: `model.Name{"hydra.core.lib.lists.sortBy.boundaryInputs"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.sortBy"}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.strings.length"}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

##### single string element

**Provisions**: `model.Name{"hydra.core.lib.lists.sortBy.boundaryInputs"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.sortBy"}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.strings.length"}}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "test"}}]}}})
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "test"}}]}
```

### splitsAtFirstNonMatch

#### span less than 3

**Provisions**: `model.Name{"hydra.core.lib.lists.span.splitsAtFirstNonMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.span"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.lt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 3:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}})
expected: print.model.term
  model.Term{
    pair = (
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]})⟨model.Term⟩⟨model.Term⟩}
```

#### span all elements

**Provisions**: `model.Name{"hydra.core.lib.lists.span.splitsAtFirstNonMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.span"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.lt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 10:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    pair = (
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
        model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩}
```

#### span no elements

**Provisions**: `model.Name{"hydra.core.lib.lists.span.splitsAtFirstNonMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.span"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.gt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 10:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    pair = (
        model.Term{list = []⟨model.Term⟩},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]})⟨model.Term⟩⟨model.Term⟩}
```

#### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.span.splitsAtFirstNonMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.span"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.lt"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 5:int32}}}}}}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term
  model.Term{pair = (model.Term{list = []⟨model.Term⟩}, model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩}
```

### take

#### takesFromFront

##### take from beginning

**Provisions**: `model.Name{"hydra.core.lib.lists.take.takesFromFront"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.take"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 2:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

##### take all elements

**Provisions**: `model.Name{"hydra.core.lib.lists.take.takesFromFront"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.take"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

##### take more than length

**Provisions**: `model.Name{"hydra.core.lib.lists.take.takesFromFront"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.take"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

##### take from empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.take.takesFromFront"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.take"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

#### nonPositiveIsEmpty

##### take zero elements

**Provisions**: `model.Name{"hydra.core.lib.lists.take.nonPositiveIsEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.take"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

##### take negative amount

**Provisions**: `model.Name{"hydra.core.lib.lists.take.nonPositiveIsEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.take"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = -1:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

### swapsRowsAndColumns

#### square matrix

**Provisions**: `model.Name{"hydra.core.lib.lists.transpose.swapsRowsAndColumns"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.transpose"}},
        argument = model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]},
      model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]},
      model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]}]}
```

#### empty lists

**Provisions**: `model.Name{"hydra.core.lib.lists.transpose.swapsRowsAndColumns"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.transpose"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

#### single row

**Provisions**: `model.Name{"hydra.core.lib.lists.transpose.swapsRowsAndColumns"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.transpose"}},
        argument = model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]},
      model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
      model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}
```

#### single column

**Provisions**: `model.Name{"hydra.core.lib.lists.transpose.swapsRowsAndColumns"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.transpose"}},
        argument = model.Term{
          list = [
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}
```

#### ragged matrix

**Provisions**: `model.Name{"hydra.core.lib.lists.transpose.swapsRowsAndColumns"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.transpose"}},
        argument = model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]},
      model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]},
      model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]}]}
```

### uncons

#### splitsHeadAndTail

##### three elements

**Provisions**: `model.Name{"hydra.core.lib.lists.uncons.splitsHeadAndTail"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.uncons"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]})⟨model.Term⟩⟨model.Term⟩}}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.uncons.splitsHeadAndTail"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.uncons"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩}}
```

#### noneWhenEmpty

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.uncons.noneWhenEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.uncons"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### zip

#### pairsElementwise

##### equal length lists

**Provisions**: `model.Name{"hydra.core.lib.lists.zip.pairsElementwise"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.zip"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{string = "c"}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{string = "a"}})⟨model.Term⟩⟨model.Term⟩},
      model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{string = "b"}})⟨model.Term⟩⟨model.Term⟩},
      model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{string = "c"}})⟨model.Term⟩⟨model.Term⟩}]}
```

##### first list shorter

**Provisions**: `model.Name{"hydra.core.lib.lists.zip.pairsElementwise"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.zip"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{string = "c"}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{string = "a"}})⟨model.Term⟩⟨model.Term⟩},
      model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{string = "b"}})⟨model.Term⟩⟨model.Term⟩}]}
```

##### second list shorter

**Provisions**: `model.Name{"hydra.core.lib.lists.zip.pairsElementwise"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.zip"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{string = "a"}})⟨model.Term⟩⟨model.Term⟩},
      model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{string = "b"}})⟨model.Term⟩⟨model.Term⟩}]}
```

#### emptyWhenEitherEmpty

##### empty first list

**Provisions**: `model.Name{"hydra.core.lib.lists.zip.emptyWhenEitherEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.zip"}},
            argument = model.Term{
              list = []⟨model.Term⟩}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

##### empty second list

**Provisions**: `model.Name{"hydra.core.lib.lists.zip.emptyWhenEitherEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.zip"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

##### both empty lists

**Provisions**: `model.Name{"hydra.core.lib.lists.zip.emptyWhenEitherEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.zip"}},
            argument = model.Term{
              list = []⟨model.Term⟩}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

### zipWith

#### combinesElementwiseByFunction

##### addition

**Provisions**: `model.Name{"hydra.core.lib.lists.zipWith.combinesElementwiseByFunction"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.zipWith"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}}}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 9:int32}}}]}
```

##### first list shorter

**Provisions**: `model.Name{"hydra.core.lib.lists.zipWith.combinesElementwiseByFunction"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.zipWith"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}}}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}}]}
```

##### second list shorter

**Provisions**: `model.Name{"hydra.core.lib.lists.zipWith.combinesElementwiseByFunction"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.zipWith"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}}}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}}]}
```

##### string concatenation

**Provisions**: `model.Name{"hydra.core.lib.lists.zipWith.combinesElementwiseByFunction"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.zipWith"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.strings.concat2"}}}},
            argument = model.Term{
              list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "1"}}, model.Term{literal = model.Literal{string = "2"}}]}}})
expected: print.model.term
  model.Term{
    list = [model.Term{literal = model.Literal{string = "a1"}}, model.Term{literal = model.Literal{string = "b2"}}]}
```

#### emptyWhenEitherEmpty

##### empty first list

**Provisions**: `model.Name{"hydra.core.lib.lists.zipWith.emptyWhenEitherEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.zipWith"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}}}},
            argument = model.Term{
              list = []⟨model.Term⟩}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

##### empty second list

**Provisions**: `model.Name{"hydra.core.lib.lists.zipWith.emptyWhenEitherEmpty"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.zipWith"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}}}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```
