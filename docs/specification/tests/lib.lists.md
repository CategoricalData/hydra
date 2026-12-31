<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.lists

Generated from the kernel test module `hydra.core.test.lib.lists` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/lists.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.lib.sets as sets
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.reduction as reduction
import hydra.core.test.testGraph as testGraph
import hydra.core.test.utils as utils
import hydra.core.testing as testing
import hydra.core.typing as typing
```

## hydra.core.lib.lists primitives

### apply

#### sequentialComposition

##### string transformations

**Provisions**: `model.Name{"hydra.core.lib.lists.apply.sequentialComposition"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.apply"
      [
        model.Term{
          list = [
            model.Term{variable = model.Name{"hydra.core.lib.strings.toUpper"}},
            model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}}]},
        model.Term{
          list = [
            model.Term{literal = model.Literal{string = "One"}},
            model.Term{literal = model.Literal{string = "Two"}},
            model.Term{literal = model.Literal{string = "Three"}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.apply"
      [model.Term{list = [model.Term{variable = model.Name{"hydra.core.lib.strings.toUpper"}}]}, model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

##### single function

**Provisions**: `model.Name{"hydra.core.lib.lists.apply.identityCases"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.apply"
      [
        model.Term{list = [model.Term{variable = model.Name{"hydra.core.lib.strings.toUpper"}}]},
        model.Term{list = [model.Term{literal = model.Literal{string = "hello"}}]}]))
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "HELLO"}}]}
```

##### single input

**Provisions**: `model.Name{"hydra.core.lib.lists.apply.identityCases"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.apply"
      [
        model.Term{
          list = [
            model.Term{variable = model.Name{"hydra.core.lib.strings.toUpper"}},
            model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}}]},
        model.Term{list = [model.Term{literal = model.Literal{string = "Test"}}]}]))
expected: print.model.term
  model.Term{
    list = [model.Term{literal = model.Literal{string = "TEST"}}, model.Term{literal = model.Literal{string = "test"}}]}
```

### bind

#### flatMapsOverElements

##### negation function

**Provisions**: `model.Name{"hydra.core.lib.lists.bind.flatMapsOverElements"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.bind"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]},
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.singleton"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.negate"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}}}}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.bind"
      [
        model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]},
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.singleton"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.negate"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}}}}]))
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -5:int32}}}]}
```

##### duplicate elements

**Provisions**: `model.Name{"hydra.core.lib.lists.bind.flatMapsOverElements"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.bind"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.singleton"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.negate"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}}}}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.bind"
      [
        model.Term{list = []},
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.singleton"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.negate"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}}}}]))
expected: print.model.term model.Term{list = []}
```

### compose

#### composes two list-returning functions

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.compose"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                          int32 = 10:int32}}}}}]}}},
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none,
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
                          int32 = 1:int32}}}}}]}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.compose"
      [
        model.Term{lambda = model.Lambda{parameter = model.Name{"_"}, domain = none, body = model.Term{list = []}}},
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none,
            body = model.Term{list = [model.Term{variable = model.Name{"y"}}]}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]))
expected: print.model.term model.Term{list = []}
```

### concat

#### flattensPreservingOrder

##### multiple non-empty lists

**Provisions**: `model.Name{"hydra.core.lib.lists.concat.flattensPreservingOrder"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.concat"
      [
        model.Term{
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
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 8:int32}}}]}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.concat"
      [
        model.Term{
          list = [
            model.Term{list = []},
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
            model.Term{list = []},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.concat"
      [
        model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.concat"
      [model.Term{list = [model.Term{list = []}, model.Term{list = []}, model.Term{list = []}]}]))
expected: print.model.term model.Term{list = []}
```

##### empty list of lists

**Provisions**: `model.Name{"hydra.core.lib.lists.concat.emptyInputs"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.concat" [model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

### concat2

#### appendsPreservingOrder

##### two non-empty lists

**Provisions**: `model.Name{"hydra.core.lib.lists.concat2.appendsPreservingOrder"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.concat2"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.concat2"
      [
        model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]},
        model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}]))
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

##### string lists

**Provisions**: `model.Name{"hydra.core.lib.lists.concat2.appendsPreservingOrder"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.concat2"
      [
        model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]},
        model.Term{
          list = [model.Term{literal = model.Literal{string = "c"}}, model.Term{literal = model.Literal{string = "d"}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.concat2"
      [
        model.Term{list = []},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}]))
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

##### second list empty

**Provisions**: `model.Name{"hydra.core.lib.lists.concat2.identityOnEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.concat2"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
        model.Term{list = []}]))
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

##### both lists empty

**Provisions**: `model.Name{"hydra.core.lib.lists.concat2.identityOnEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.concat2" [model.Term{list = []}, model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

### prependsElement

#### cons to non-empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.cons.prependsElement"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.cons"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.cons"
      [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}, model.Term{list = []}]))
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

#### cons negative number

**Provisions**: `model.Name{"hydra.core.lib.lists.cons.prependsElement"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.cons"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.cons"
      [
        model.Term{literal = model.Literal{string = "hello"}},
        model.Term{list = [model.Term{literal = model.Literal{string = "world"}}]}]))
expected: print.model.term
  model.Term{
    list = [model.Term{literal = model.Literal{string = "hello"}}, model.Term{literal = model.Literal{string = "world"}}]}
```

### drop

#### dropsFromFront

##### drop from beginning

**Provisions**: `model.Name{"hydra.core.lib.lists.drop.dropsFromFront"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.drop"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.drop"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term model.Term{list = []}
```

##### drop more than length

**Provisions**: `model.Name{"hydra.core.lib.lists.drop.dropsFromFront"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.drop"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}]))
expected: print.model.term model.Term{list = []}
```

##### drop from empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.drop.dropsFromFront"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.drop"
      [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}, model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

#### nonPositiveIsIdentity

##### drop zero elements

**Provisions**: `model.Name{"hydra.core.lib.lists.drop.nonPositiveIsIdentity"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.drop"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.drop"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.dropWhile"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 3:int32}}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.dropWhile"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 10:int32}}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term model.Term{list = []}
```

#### drop no elements

**Provisions**: `model.Name{"hydra.core.lib.lists.dropWhile.dropsLeadingMatches"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.dropWhile"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 0:int32}}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.dropWhile"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 5:int32}}}}}}},
        model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

### elem

#### testsSetMembership

##### element present

**Provisions**: `model.Name{"hydra.core.lib.lists.member.testsSetMembership"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.member"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### single element present

**Provisions**: `model.Name{"hydra.core.lib.lists.member.testsSetMembership"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.member"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### duplicate elements

**Provisions**: `model.Name{"hydra.core.lib.lists.member.testsSetMembership"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.member"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### string element present

**Provisions**: `model.Name{"hydra.core.lib.lists.member.testsSetMembership"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.member"
      [
        model.Term{literal = model.Literal{string = "hello"}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{string = "world"}},
            model.Term{literal = model.Literal{string = "hello"}},
            model.Term{literal = model.Literal{string = "test"}}]}]))
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### falseWhenAbsentOrEmpty

##### element not present

**Provisions**: `model.Name{"hydra.core.lib.lists.member.falseWhenAbsentOrEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.member"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.member.falseWhenAbsentOrEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.member"
      [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}, model.Term{list = []}]))
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### single element not present

**Provisions**: `model.Name{"hydra.core.lib.lists.member.falseWhenAbsentOrEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.member"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
        model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### string element not present

**Provisions**: `model.Name{"hydra.core.lib.lists.member.falseWhenAbsentOrEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.member"
      [
        model.Term{literal = model.Literal{string = "missing"}},
        model.Term{
          list = [model.Term{literal = model.Literal{string = "world"}}, model.Term{literal = model.Literal{string = "hello"}}]}]))
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

### filter

#### keepsMatchingElements

##### filter positive numbers

**Provisions**: `model.Name{"hydra.core.lib.lists.filter.keepsMatchingElements"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.filter"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 0:int32}}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.filter"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 10:int32}}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.filter"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 10:int32}}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term model.Term{list = []}
```

#### emptyInput

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.filter.emptyInput"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.filter"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 0:int32}}}}}}},
        model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

### find

#### returnsFirstMatch

##### find existing element

**Provisions**: `model.Name{"hydra.core.lib.lists.find.returnsFirstMatch"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.find"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 3:int32}}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}]))
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}}
```

##### find first matching

**Provisions**: `model.Name{"hydra.core.lib.lists.find.returnsFirstMatch"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.find"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 0:int32}}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}
```

##### find single element

**Provisions**: `model.Name{"hydra.core.lib.lists.find.returnsFirstMatch"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.find"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 42:int32}}}}}}},
        model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}]))
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}}
```

#### noneWhenNoMatchOrEmpty

##### find no match

**Provisions**: `model.Name{"hydra.core.lib.lists.find.noneWhenNoMatchOrEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.find"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 10:int32}}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term model.Term{optional = none}
```

##### find in empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.find.noneWhenNoMatchOrEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.find"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 0:int32}}}}}}},
        model.Term{list = []}]))
expected: print.model.term model.Term{optional = none}
```

### foldList

#### branches the accumulator at each element

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.foldList"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"acc"},
            domain = none,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none,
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
                        argument = model.Term{variable = model.Name{"x"}}}}]}}}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.foldList"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"acc"},
            domain = none,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none,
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
                        argument = model.Term{variable = model.Name{"x"}}}}]}}}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
        model.Term{list = []}]))
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}]}
```

### foldl

#### appliesLeftAssociatively

##### sum with addition

**Provisions**: `model.Name{"hydra.core.lib.lists.foldl.appliesLeftAssociatively"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.foldl"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.add"}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}
```

##### product with multiplication

**Provisions**: `model.Name{"hydra.core.lib.lists.foldl.appliesLeftAssociatively"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.foldl"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.mul"}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 24:int32}}}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.foldl.appliesLeftAssociatively"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.foldl"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.add"}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
        model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 15:int32}}}
```

##### subtraction fold

**Provisions**: `model.Name{"hydra.core.lib.lists.foldl.appliesLeftAssociatively"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.foldl"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.sub"}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}
```

#### emptyListReturnsAccumulator

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.foldl.emptyListReturnsAccumulator"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.foldl"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.add"}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
        model.Term{list = []}]))
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}
```

### foldr

#### appliesRightAssociatively

##### subtraction fold right

**Provisions**: `model.Name{"hydra.core.lib.lists.foldr.appliesRightAssociatively"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.foldr"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.sub"}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.foldr.appliesRightAssociatively"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.foldr"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.add"}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
        model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 15:int32}}}
```

##### sum with addition

**Provisions**: `model.Name{"hydra.core.lib.lists.foldr.appliesRightAssociatively"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.foldr"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.add"}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}
```

##### subtraction vs foldl

**Provisions**: `model.Name{"hydra.core.lib.lists.foldr.appliesRightAssociatively"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.foldr"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.sub"}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -8:int32}}}
```

#### emptyListReturnsAccumulator

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.foldr.emptyListReturnsAccumulator"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.foldr"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.add"}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
        model.Term{list = []}]))
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}
```

### group

#### groupsConsecutiveDuplicates

##### consecutive duplicates

**Provisions**: `model.Name{"hydra.core.lib.lists.group.groupsConsecutiveDuplicates"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.group"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.group"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.group"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.group"
      [model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]))
expected: print.model.term
  model.Term{
    list = [model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]}
```

#### emptyInput

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.group.emptyInput"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.group" [model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

### intercalate

#### insertsSeparatorBetweenLists

##### double zero separator

**Provisions**: `model.Name{"hydra.core.lib.lists.join.insertsSeparatorBetweenLists"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.join"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]},
        model.Term{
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
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 8:int32}}}]}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.join"
      [
        model.Term{list = []},
        model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.join"
      [
        model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 99:int32}}}]},
        model.Term{
          list = [
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.join"
      [
        model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]},
        model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.join"
      [
        model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]},
        model.Term{
          list = [
            model.Term{list = []},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]},
            model.Term{list = []}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.join"
      [
        model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]},
        model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

### intersperse

#### insertsElementBetweenItems

##### string interspersion

**Provisions**: `model.Name{"hydra.core.lib.lists.intersperse.insertsElementBetweenItems"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.intersperse"
      [
        model.Term{literal = model.Literal{string = "and"}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{string = "one"}},
            model.Term{literal = model.Literal{string = "two"}},
            model.Term{literal = model.Literal{string = "three"}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.intersperse"
      [
        model.Term{literal = model.Literal{string = "+"}},
        model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.intersperse"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.intersperse"
      [
        model.Term{literal = model.Literal{string = "x"}},
        model.Term{list = [model.Term{literal = model.Literal{string = "only"}}]}]))
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "only"}}]}
```

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.intersperse.noInsertionBelowTwoElements"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.intersperse"
      [model.Term{literal = model.Literal{string = "x"}}, model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

### countsElements

#### three elements

**Provisions**: `model.Name{"hydra.core.lib.lists.length.countsElements"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.length"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}
```

#### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.length.countsElements"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.length" [model.Term{list = []}]))
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}
```

#### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.length.countsElements"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.length"
      [model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}
```

#### many elements

**Provisions**: `model.Name{"hydra.core.lib.lists.length.countsElements"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.length"
      [
        model.Term{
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
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}
```

#### string list

**Provisions**: `model.Name{"hydra.core.lib.lists.length.countsElements"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.length"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{string = "c"}}]}]))
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}
```

### map

#### appliesFunctionElementwise

##### string to uppercase

**Provisions**: `model.Name{"hydra.core.lib.lists.map.appliesFunctionElementwise"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.map"
      [
        model.Term{variable = model.Name{"hydra.core.lib.strings.toUpper"}},
        model.Term{
          list = [model.Term{literal = model.Literal{string = "one"}}, model.Term{literal = model.Literal{string = "two"}}]}]))
expected: print.model.term
  model.Term{
    list = [model.Term{literal = model.Literal{string = "ONE"}}, model.Term{literal = model.Literal{string = "TWO"}}]}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.map.appliesFunctionElementwise"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.map"
      [
        model.Term{variable = model.Name{"hydra.core.lib.strings.toUpper"}},
        model.Term{list = [model.Term{literal = model.Literal{string = "hello"}}]}]))
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "HELLO"}}]}
```

##### number negation

**Provisions**: `model.Name{"hydra.core.lib.lists.map.appliesFunctionElementwise"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.map"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.negate"}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.map"
      [model.Term{variable = model.Name{"hydra.core.lib.strings.toUpper"}}, model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

##### identity function

**Provisions**: `model.Name{"hydra.core.lib.lists.map.identityAndEmptyCases"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.map"
      [
        model.Term{variable = model.Name{"hydra.core.lib.functions.identity"}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.mapList"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      list = []}}},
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
                              int32 = 11:int32}}}}}]}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.mapList"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      list = []}}},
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
                              int32 = 11:int32}}}}}]}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]}]))
expected: print.model.term model.Term{list = []}
```

#### empty input yields the single empty combination

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.mapList"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      list = []}}},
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
                              int32 = 11:int32}}}}}]}}}}},
        model.Term{list = []}]))
expected: print.model.term model.Term{list = [model.Term{list = []}]}
```

### mapOptional

#### present value with choices

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.mapOptional"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      list = []}}},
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
                              int32 = 31:int32}}}}}]}}}}},
        model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}]))
expected: print.model.term
  model.Term{
    list = [
      model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 33:int32}}}},
      model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 34:int32}}}}]}
```

#### present value with no choices

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.mapOptional"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      list = []}}},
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
                              int32 = 31:int32}}}}}]}}}}},
        model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]))
expected: print.model.term model.Term{list = []}
```

#### none yields a single-element list containing none

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.mapOptional"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      list = []}}},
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
                              int32 = 31:int32}}}}}]}}}}},
        model.Term{optional = none}]))
expected: print.model.term model.Term{list = [model.Term{optional = none}]}
```

### mapSet

#### two elements, two choices each

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.mapSet"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      list = []}}},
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
                              int32 = 21:int32}}}}}]}}}}},
        model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.mapSet"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      list = []}}},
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
                              int32 = 21:int32}}}}}]}}}}},
        model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}}]))
expected: print.model.term model.Term{list = []}
```

#### empty input yields the single empty combination

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.mapSet"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      list = []}}},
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
                              int32 = 21:int32}}}}}]}}}}},
        model.Term{set = set{}}]))
expected: print.model.term model.Term{list = [model.Term{set = set{}}]}
```

### maybeAt

#### returnsElementAtIndex

##### valid index

**Provisions**: `model.Name{"hydra.core.lib.lists.at.returnsElementAtIndex"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.at"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}]}]))
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}
```

##### first element

**Provisions**: `model.Name{"hydra.core.lib.lists.at.returnsElementAtIndex"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.at"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}]}]))
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}}
```

##### last element

**Provisions**: `model.Name{"hydra.core.lib.lists.at.returnsElementAtIndex"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.at"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}]}]))
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}
```

#### noneWhenOutOfRange

##### out of bounds

**Provisions**: `model.Name{"hydra.core.lib.lists.at.noneWhenOutOfRange"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.at"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}]}]))
expected: print.model.term model.Term{optional = none}
```

##### negative index

**Provisions**: `model.Name{"hydra.core.lib.lists.at.noneWhenOutOfRange"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.at"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}]}]))
expected: print.model.term model.Term{optional = none}
```

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.at.noneWhenOutOfRange"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.at"
      [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}, model.Term{list = []}]))
expected: print.model.term model.Term{optional = none}
```

### maybeHead

#### returnsFirstElement

##### non-empty int list

**Provisions**: `model.Name{"hydra.core.lib.lists.head.returnsFirstElement"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.head"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.head.returnsFirstElement"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.head"
      [model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}]))
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}}
```

##### non-empty string list

**Provisions**: `model.Name{"hydra.core.lib.lists.head.returnsFirstElement"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.head"
      [
        model.Term{
          list = [model.Term{literal = model.Literal{string = "hello"}}, model.Term{literal = model.Literal{string = "world"}}]}]))
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = "hello"}}}
```

#### noneWhenEmpty

##### empty int list

**Provisions**: `model.Name{"hydra.core.lib.lists.head.noneWhenEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.head" [model.Term{list = []}]))
expected: print.model.term model.Term{optional = none}
```

##### empty string list

**Provisions**: `model.Name{"hydra.core.lib.lists.head.noneWhenEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.head" [model.Term{list = []}]))
expected: print.model.term model.Term{optional = none}
```

### maybeInit

#### returnsAllButLast

##### three elements

**Provisions**: `model.Name{"hydra.core.lib.lists.init.returnsAllButLast"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.init"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.init"
      [model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}]))
expected: print.model.term model.Term{optional = given model.Term{list = []}}
```

##### string list

**Provisions**: `model.Name{"hydra.core.lib.lists.init.returnsAllButLast"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.init"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{string = "c"}}]}]))
expected: print.model.term
  model.Term{
    optional = given model.Term{
        list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]}}
```

#### noneWhenEmpty

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.init.noneWhenEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.init" [model.Term{list = []}]))
expected: print.model.term model.Term{optional = none}
```

### maybeLast

#### returnsLastElement

##### three elements

**Provisions**: `model.Name{"hydra.core.lib.lists.last.returnsLastElement"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.last"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.last.returnsLastElement"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.last"
      [model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}]))
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}}
```

##### string list

**Provisions**: `model.Name{"hydra.core.lib.lists.last.returnsLastElement"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.last"
      [
        model.Term{
          list = [model.Term{literal = model.Literal{string = "hello"}}, model.Term{literal = model.Literal{string = "world"}}]}]))
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = "world"}}}
```

#### noneWhenEmpty

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.last.noneWhenEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.last" [model.Term{list = []}]))
expected: print.model.term model.Term{optional = none}
```

### maybeTail

#### returnsAllButFirst

##### three elements

**Provisions**: `model.Name{"hydra.core.lib.lists.tail.returnsAllButFirst"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.tail"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.tail"
      [model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}]))
expected: print.model.term model.Term{optional = given model.Term{list = []}}
```

##### string list

**Provisions**: `model.Name{"hydra.core.lib.lists.tail.returnsAllButFirst"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.tail"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{string = "c"}}]}]))
expected: print.model.term
  model.Term{
    optional = given model.Term{
        list = [model.Term{literal = model.Literal{string = "b"}}, model.Term{literal = model.Literal{string = "c"}}]}}
```

#### noneWhenEmpty

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.tail.noneWhenEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.tail" [model.Term{list = []}]))
expected: print.model.term model.Term{optional = none}
```

### nub

#### removesDuplicatesPreservingFirstOccurrence

##### remove duplicates

**Provisions**: `model.Name{"hydra.core.lib.lists.distinct.removesDuplicatesPreservingFirstOccurrence"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.distinct"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.distinct"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.distinct"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]))
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.distinct.removesDuplicatesPreservingFirstOccurrence"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.distinct"
      [model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]))
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

##### string duplicates

**Provisions**: `model.Name{"hydra.core.lib.lists.distinct.removesDuplicatesPreservingFirstOccurrence"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.distinct"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "c"}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.distinct" [model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

### testsZeroLength

#### empty int list

**Provisions**: `model.Name{"hydra.core.lib.lists.isEmpty.testsZeroLength"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.isEmpty" [model.Term{list = []}]))
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.isEmpty.testsZeroLength"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.isEmpty"
      [model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### multiple elements

**Provisions**: `model.Name{"hydra.core.lib.lists.isEmpty.testsZeroLength"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.isEmpty"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### empty string list

**Provisions**: `model.Name{"hydra.core.lib.lists.isEmpty.testsZeroLength"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.isEmpty" [model.Term{list = []}]))
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### non-empty string list

**Provisions**: `model.Name{"hydra.core.lib.lists.isEmpty.testsZeroLength"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.isEmpty"
      [model.Term{list = [model.Term{literal = model.Literal{string = "a"}}]}]))
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

### partition

#### splitsBySatisfaction

##### partition greater than 3

**Provisions**: `model.Name{"hydra.core.lib.lists.partition.splitsBySatisfaction"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.partition"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 3:int32}}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]}]))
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
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]})}
```

##### partition even numbers

**Provisions**: `model.Name{"hydra.core.lib.lists.partition.splitsBySatisfaction"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.partition"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.math.even"}},
                argument = model.Term{
                  variable = model.Name{"x"}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]}]))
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
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]})}
```

#### boundaryCases

##### partition all elements

**Provisions**: `model.Name{"hydra.core.lib.lists.partition.boundaryCases"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.partition"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 10:int32}}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term
  model.Term{
    pair = (
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
        model.Term{list = []})}
```

##### partition no elements

**Provisions**: `model.Name{"hydra.core.lib.lists.partition.boundaryCases"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.partition"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 10:int32}}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term
  model.Term{
    pair = (
        model.Term{list = []},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]})}
```

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.partition.boundaryCases"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.partition"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 5:int32}}}}}}},
        model.Term{list = []}]))
expected: print.model.term model.Term{pair = (model.Term{list = []}, model.Term{list = []})}
```

### repeatsValueNTimes

#### replicate three times

**Provisions**: `model.Name{"hydra.core.lib.lists.replicate.repeatsValueNTimes"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.replicate"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.replicate"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]))
expected: print.model.term model.Term{list = []}
```

#### replicate once

**Provisions**: `model.Name{"hydra.core.lib.lists.replicate.repeatsValueNTimes"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.replicate"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 99:int32}}}]))
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 99:int32}}}]}
```

#### replicate string

**Provisions**: `model.Name{"hydra.core.lib.lists.replicate.repeatsValueNTimes"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.replicate"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
        model.Term{literal = model.Literal{string = "hello"}}]))
expected: print.model.term
  model.Term{
    list = [model.Term{literal = model.Literal{string = "hello"}}, model.Term{literal = model.Literal{string = "hello"}}]}
```

### reversesElementOrder

#### multiple elements

**Provisions**: `model.Name{"hydra.core.lib.lists.reverse.reversesElementOrder"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.reverse"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.reverse"
      [model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]))
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

#### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.reverse.reversesElementOrder"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.reverse" [model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

#### two elements

**Provisions**: `model.Name{"hydra.core.lib.lists.reverse.reversesElementOrder"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.reverse"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}]))
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

#### string list

**Provisions**: `model.Name{"hydra.core.lib.lists.reverse.reversesElementOrder"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.reverse"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{string = "c"}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.singleton"
      [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]))
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}
```

#### negative number

**Provisions**: `model.Name{"hydra.core.lib.lists.singleton.wrapsOneElement"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.singleton"
      [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}}]))
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}}]}
```

#### zero

**Provisions**: `model.Name{"hydra.core.lib.lists.singleton.wrapsOneElement"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.singleton"
      [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]))
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]}
```

#### string element

**Provisions**: `model.Name{"hydra.core.lib.lists.singleton.wrapsOneElement"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.singleton" [model.Term{literal = model.Literal{string = "hello"}}]))
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "hello"}}]}
```

### ordersAscending

#### unsorted numbers

**Provisions**: `model.Name{"hydra.core.lib.lists.sort.ordersAscending"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.sort"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.sort"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.sort"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.sort"
      [model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]))
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

#### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.sort.ordersAscending"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.sort" [model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

#### duplicates

**Provisions**: `model.Name{"hydra.core.lib.lists.sort.ordersAscending"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.sort"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.sort"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{string = "zebra"}},
            model.Term{literal = model.Literal{string = "apple"}},
            model.Term{literal = model.Literal{string = "banana"}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.sortBy"
      [
        model.Term{variable = model.Name{"hydra.core.lib.strings.length"}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{string = "hello"}},
            model.Term{literal = model.Literal{string = "hi"}},
            model.Term{literal = model.Literal{string = "world"}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.sortBy"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.negate"}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.sortBy"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.abs"}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.sortBy"
      [model.Term{variable = model.Name{"hydra.core.lib.strings.length"}}, model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

##### single string element

**Provisions**: `model.Name{"hydra.core.lib.lists.sortBy.boundaryInputs"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.sortBy"
      [
        model.Term{variable = model.Name{"hydra.core.lib.strings.length"}},
        model.Term{list = [model.Term{literal = model.Literal{string = "test"}}]}]))
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "test"}}]}
```

### splitsAtFirstNonMatch

#### span less than 3

**Provisions**: `model.Name{"hydra.core.lib.lists.span.splitsAtFirstNonMatch"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.span"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 3:int32}}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}]))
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
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]})}
```

#### span all elements

**Provisions**: `model.Name{"hydra.core.lib.lists.span.splitsAtFirstNonMatch"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.span"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 10:int32}}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term
  model.Term{
    pair = (
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
        model.Term{list = []})}
```

#### span no elements

**Provisions**: `model.Name{"hydra.core.lib.lists.span.splitsAtFirstNonMatch"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.span"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 10:int32}}}}}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term
  model.Term{
    pair = (
        model.Term{list = []},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]})}
```

#### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.span.splitsAtFirstNonMatch"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.span"
      [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none,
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
                      int32 = 5:int32}}}}}}},
        model.Term{list = []}]))
expected: print.model.term model.Term{pair = (model.Term{list = []}, model.Term{list = []})}
```

### take

#### takesFromFront

##### take from beginning

**Provisions**: `model.Name{"hydra.core.lib.lists.take.takesFromFront"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.take"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}]))
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

##### take all elements

**Provisions**: `model.Name{"hydra.core.lib.lists.take.takesFromFront"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.take"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.take"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}]))
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

##### take from empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.take.takesFromFront"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.take"
      [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}, model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

#### nonPositiveIsEmpty

##### take zero elements

**Provisions**: `model.Name{"hydra.core.lib.lists.take.nonPositiveIsEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.take"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term model.Term{list = []}
```

##### take negative amount

**Provisions**: `model.Name{"hydra.core.lib.lists.take.nonPositiveIsEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.take"
      [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term model.Term{list = []}
```

### swapsRowsAndColumns

#### square matrix

**Provisions**: `model.Name{"hydra.core.lib.lists.transpose.swapsRowsAndColumns"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.transpose"
      [
        model.Term{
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
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.transpose" [model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

#### single row

**Provisions**: `model.Name{"hydra.core.lib.lists.transpose.swapsRowsAndColumns"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.transpose"
      [
        model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.transpose"
      [
        model.Term{
          list = [
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.transpose"
      [
        model.Term{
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
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.uncons"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term
  model.Term{
    optional = given model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]})}}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.lists.uncons.splitsHeadAndTail"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.uncons"
      [model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}]))
expected: print.model.term
  model.Term{
    optional = given model.Term{
        pair = (model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}, model.Term{list = []})}}
```

#### noneWhenEmpty

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.lists.uncons.noneWhenEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.uncons" [model.Term{list = []}]))
expected: print.model.term model.Term{optional = none}
```

### zip

#### pairsElementwise

##### equal length lists

**Provisions**: `model.Name{"hydra.core.lib.lists.zip.pairsElementwise"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.zip"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
        model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{string = "c"}}]}]))
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{string = "a"}})},
      model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{string = "b"}})},
      model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{string = "c"}})}]}
```

##### first list shorter

**Provisions**: `model.Name{"hydra.core.lib.lists.zip.pairsElementwise"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.zip"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
        model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{string = "c"}}]}]))
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{string = "a"}})},
      model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{string = "b"}})}]}
```

##### second list shorter

**Provisions**: `model.Name{"hydra.core.lib.lists.zip.pairsElementwise"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.zip"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
        model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]}]))
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{string = "a"}})},
      model.Term{
        pair = (
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{string = "b"}})}]}
```

#### emptyWhenEitherEmpty

##### empty first list

**Provisions**: `model.Name{"hydra.core.lib.lists.zip.emptyWhenEitherEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.zip"
      [
        model.Term{list = []},
        model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]}]))
expected: print.model.term model.Term{list = []}
```

##### empty second list

**Provisions**: `model.Name{"hydra.core.lib.lists.zip.emptyWhenEitherEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.zip"
      [
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
        model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

##### both empty lists

**Provisions**: `model.Name{"hydra.core.lib.lists.zip.emptyWhenEitherEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply "hydra.core.lib.lists.zip" [model.Term{list = []}, model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```

### zipWith

#### combinesElementwiseByFunction

##### addition

**Provisions**: `model.Name{"hydra.core.lib.lists.zipWith.combinesElementwiseByFunction"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.zipWith"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.add"}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]}]))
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
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.zipWith"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.add"}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}]}]))
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}}]}
```

##### second list shorter

**Provisions**: `model.Name{"hydra.core.lib.lists.zipWith.combinesElementwiseByFunction"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.zipWith"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.add"}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}]))
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}}]}
```

##### string concatenation

**Provisions**: `model.Name{"hydra.core.lib.lists.zipWith.combinesElementwiseByFunction"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.zipWith"
      [
        model.Term{variable = model.Name{"hydra.core.lib.strings.concat2"}},
        model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]},
        model.Term{
          list = [model.Term{literal = model.Literal{string = "1"}}, model.Term{literal = model.Literal{string = "2"}}]}]))
expected: print.model.term
  model.Term{
    list = [model.Term{literal = model.Literal{string = "a1"}}, model.Term{literal = model.Literal{string = "b2"}}]}
```

#### emptyWhenEitherEmpty

##### empty first list

**Provisions**: `model.Name{"hydra.core.lib.lists.zipWith.emptyWhenEitherEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.zipWith"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.add"}},
        model.Term{list = []},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]))
expected: print.model.term model.Term{list = []}
```

##### empty second list

**Provisions**: `model.Name{"hydra.core.lib.lists.zipWith.emptyWhenEitherEmpty"}`

```
actual: eithers.either
  (λe. "<<eval error>>")
  (λt. print.model.term t)
  (reduction.reduceTerm
    testGraph.testContext
    testGraph.testGraph
    true
    (utils.primApply
      "hydra.core.lib.lists.zipWith"
      [
        model.Term{variable = model.Name{"hydra.core.lib.math.add"}},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
        model.Term{list = []}]))
expected: print.model.term model.Term{list = []}
```
