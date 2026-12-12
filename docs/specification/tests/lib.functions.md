<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.functions

Generated from the kernel test module `hydra.core.test.lib.functions` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/functions.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.reduction as reduction
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
```

## hydra.core.lib.functions primitives

### identity

#### returnsArgumentUnchanged

##### integer

**Provisions**: `model.Name{"hydra.core.lib.functions.identity.returnsArgumentUnchanged"}`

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
          variable = model.Name{"hydra.core.lib.functions.identity"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

### const

#### returnsFirstArgumentIgnoringSecond

##### returns first argument, ignoring an int second argument

**Provisions**: `model.Name{"hydra.core.lib.functions.const.returnsFirstArgumentIgnoringSecond"}`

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
              variable = model.Name{"hydra.core.lib.functions.const"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "ignored"}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}
```

##### returns first argument, ignoring a string second argument

**Provisions**: `model.Name{"hydra.core.lib.functions.const.returnsFirstArgumentIgnoringSecond"}`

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
              variable = model.Name{"hydra.core.lib.functions.const"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a"}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 99:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "a"}}
```

### compose

#### compose(negate, increment, 5) = negate(increment(5))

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
                  variable = model.Name{"hydra.core.lib.functions.compose"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.negate"}}}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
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
                          int32 = 1:int32}}}}}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -6:int32}}}
```

### flip

#### swapsArgumentOrder

##### flip(gt, 5, 3) = gt(3, 5)

**Provisions**: `model.Name{"hydra.core.lib.functions.flip.swapsArgumentOrder"}`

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
                  variable = model.Name{"hydra.core.lib.functions.flip"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.ordering.gt"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### flip(gt, 3, 5) = gt(5, 3)

**Provisions**: `model.Name{"hydra.core.lib.functions.flip.swapsArgumentOrder"}`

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
                  variable = model.Name{"hydra.core.lib.functions.flip"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.ordering.gt"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```
