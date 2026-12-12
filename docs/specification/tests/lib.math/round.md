<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.math / round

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

### round

#### roundsToNearestTiesToEvenAsFloat

##### round 3.4

**Provisions**: `model.Name{"hydra.core.lib.math.round.roundsToNearestTiesToEvenAsFloat"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.round"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.4:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.0:float64}}}
```

##### round 3.5

**Provisions**: `model.Name{"hydra.core.lib.math.round.roundsToNearestTiesToEvenAsFloat"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.round"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 4.0:float64}}}
```

##### round 3.6

**Provisions**: `model.Name{"hydra.core.lib.math.round.roundsToNearestTiesToEvenAsFloat"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.round"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.6:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 4.0:float64}}}
```

##### round -3.4

**Provisions**: `model.Name{"hydra.core.lib.math.round.roundsToNearestTiesToEvenAsFloat"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.round"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -3.4:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -3.0:float64}}}
```

##### round -3.5

**Provisions**: `model.Name{"hydra.core.lib.math.round.roundsToNearestTiesToEvenAsFloat"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.round"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -3.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -4.0:float64}}}
```

#### ieeeSpecialValuesPassThrough

##### round NaN

**Provisions**: `model.Name{"hydra.core.lib.math.round.ieeeSpecialValuesPassThrough"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.round"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = NaN:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### round +Inf

**Provisions**: `model.Name{"hydra.core.lib.math.round.ieeeSpecialValuesPassThrough"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.round"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = Infinity:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = Infinity:float64}}}
```

##### round -Inf

**Provisions**: `model.Name{"hydra.core.lib.math.round.ieeeSpecialValuesPassThrough"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.round"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -Infinity:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -Infinity:float64}}}
```
