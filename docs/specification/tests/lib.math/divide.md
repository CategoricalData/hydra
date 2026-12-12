<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.math / divide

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

### divide

#### roundsToNearestPerIeee754

##### f64 nominal

**Provisions**: `model.Name{"hydra.core.lib.math.divide.roundsToNearestPerIeee754"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 7.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.5:float64}}}
```

##### f64 round

**Provisions**: `model.Name{"hydra.core.lib.math.divide.roundsToNearestPerIeee754"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.3333333333333333:float64}}}
```

##### f64 overflow

**Provisions**: `model.Name{"hydra.core.lib.math.divide.roundsToNearestPerIeee754"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.0e308:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0e-10:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = Infinity:float64}}}
```

##### f64 subnormal

**Provisions**: `model.Name{"hydra.core.lib.math.divide.roundsToNearestPerIeee754"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 2.2250738585072014e-308:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.0:float64}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.1125369292536007e-308:float64}}}
```

##### f64 underflow

**Provisions**: `model.Name{"hydra.core.lib.math.divide.roundsToNearestPerIeee754"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 5.0e-324:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

##### f32 nominal

**Provisions**: `model.Name{"hydra.core.lib.math.divide.roundsToNearestPerIeee754"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float32 = 7.0:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 2.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 3.5:float32}}}
```

##### f32 round

**Provisions**: `model.Name{"hydra.core.lib.math.divide.roundsToNearestPerIeee754"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float32 = 1.0:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 3.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 0.33333334:float32}}}
```

##### f32 overflow

**Provisions**: `model.Name{"hydra.core.lib.math.divide.roundsToNearestPerIeee754"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float32 = 3.4028235e38:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 1.0e-10:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = Infinity:float32}}}
```

##### f32 subnormal

**Provisions**: `model.Name{"hydra.core.lib.math.divide.roundsToNearestPerIeee754"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float32 = 1.1754944e-38:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 2.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 5.877472e-39:float32}}}
```

##### f32 underflow

**Provisions**: `model.Name{"hydra.core.lib.math.divide.roundsToNearestPerIeee754"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float32 = 1.0e-45:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 2.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 0.0:float32}}}
```

#### ieeeSpecialValuesAndSignedZeroDivision

##### f64 pos over pos zero

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = Infinity:float64}}}
```

##### f64 pos over neg zero

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -Infinity:float64}}}
```

##### f64 neg over pos zero

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = -1.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -Infinity:float64}}}
```

##### f64 neg over neg zero

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = -1.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = Infinity:float64}}}
```

##### f64 zero over zero

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 0.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### f64 negzero over zero

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = -0.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### f64 inf over inf

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = Infinity:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = Infinity:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### f64 inf over finite

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = Infinity:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = Infinity:float64}}}
```

##### f64 inf over neg finite

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = Infinity:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -2.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -Infinity:float64}}}
```

##### f64 finite over inf

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = Infinity:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

##### f64 finite over neg inf

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -Infinity:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.0:float64}}}
```

##### f64 NaN dividend

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = NaN:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### f32 pos over pos zero

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float32 = 1.0:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 0.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = Infinity:float32}}}
```

##### f32 neg over pos zero

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float32 = -1.0:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 0.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = -Infinity:float32}}}
```

##### f32 pos over neg zero

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float32 = 1.0:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = -0.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = -Infinity:float32}}}
```

##### f32 zero over zero

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float32 = 0.0:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 0.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = NaN:float32}}}
```

##### f32 inf over inf

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float32 = Infinity:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = Infinity:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = NaN:float32}}}
```

##### f32 finite over inf

**Provisions**: `model.Name{"hydra.core.lib.math.divide.ieeeSpecialValuesAndSignedZeroDivision"}`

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float32 = 1.0:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = Infinity:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 0.0:float32}}}
```
