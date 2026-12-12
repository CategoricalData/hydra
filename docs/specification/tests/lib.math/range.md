<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.math / range

Part of [hydra.core.test.lib.math](../lib.math.md).

Generated from the kernel test module `hydra.core.test.lib.math` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/math.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.reduction as reduction
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
```

### range

#### generatesHalfOpenAscendingSequence

##### ascending range

**Provisions**: `model.Name{"hydra.core.lib.math.range.generatesHalfOpenAscendingSequence"}`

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
              variable = model.Name{"hydra.core.lib.math.range"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 6:int32}}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}
```

##### single element

**Provisions**: `model.Name{"hydra.core.lib.math.range.generatesHalfOpenAscendingSequence"}`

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
              variable = model.Name{"hydra.core.lib.math.range"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 6:int32}}}}})
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}
```

##### two elements

**Provisions**: `model.Name{"hydra.core.lib.math.range.generatesHalfOpenAscendingSequence"}`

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
              variable = model.Name{"hydra.core.lib.math.range"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}
```

##### negative start

**Provisions**: `model.Name{"hydra.core.lib.math.range.generatesHalfOpenAscendingSequence"}`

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
              variable = model.Name{"hydra.core.lib.math.range"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = -2:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

##### produce n items idiom, 0-indexed

**Provisions**: `model.Name{"hydra.core.lib.math.range.generatesHalfOpenAscendingSequence"}`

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
              variable = model.Name{"hydra.core.lib.math.range"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}
```

##### produce n items idiom, 1-indexed values preserved

**Provisions**: `model.Name{"hydra.core.lib.math.range.generatesHalfOpenAscendingSequence"}`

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
              variable = model.Name{"hydra.core.lib.math.range"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 6:int32}}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}
```

#### emptyWhenBoundsEqualOrDescending

##### empty range, equal bounds

**Provisions**: `model.Name{"hydra.core.lib.math.range.emptyWhenBoundsEqualOrDescending"}`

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
              variable = model.Name{"hydra.core.lib.math.range"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

##### empty range, descending bounds

**Provisions**: `model.Name{"hydra.core.lib.math.range.emptyWhenBoundsEqualOrDescending"}`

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
              variable = model.Name{"hydra.core.lib.math.range"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```
