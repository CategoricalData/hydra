<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.math / logBase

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

### logBase

#### logarithmInArbitraryBase

##### log10 1

**Provisions**: `model.Name{"hydra.core.lib.math.logBase.logarithmInArbitraryBase"}`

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
              variable = model.Name{"hydra.core.lib.math.logBase"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 10.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

##### log10 10

**Provisions**: `model.Name{"hydra.core.lib.math.logBase.logarithmInArbitraryBase"}`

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
              variable = model.Name{"hydra.core.lib.math.logBase"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 10.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 10.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0:float64}}}
```

##### log10 100

**Provisions**: `model.Name{"hydra.core.lib.math.logBase.logarithmInArbitraryBase"}`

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
              variable = model.Name{"hydra.core.lib.math.logBase"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 10.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 100.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 2.0:float64}}}
```

##### log2 8

**Provisions**: `model.Name{"hydra.core.lib.math.logBase.logarithmInArbitraryBase"}`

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
              variable = model.Name{"hydra.core.lib.math.logBase"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 2.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 8.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.0:float64}}}
```

##### log2 10

**Provisions**: `model.Name{"hydra.core.lib.math.logBase.logarithmInArbitraryBase"}`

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
              variable = model.Name{"hydra.core.lib.math.roundFloat64"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 12:int32}}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.math.logBase"}},
                argument = model.Term{
                  literal = model.Literal{
                    float = model.FloatValue{
                      float64 = 2.0:float64}}}}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 10.0:float64}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.32192809489:float64}}}
```

#### inheritsLogsSpecialCaseBehaviorInEachArgument

##### logBase 10 0

**Provisions**: `model.Name{"hydra.core.lib.math.logBase.inheritsLogsSpecialCaseBehaviorInEachArgument"}`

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
              variable = model.Name{"hydra.core.lib.math.logBase"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 10.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -Infinity:float64}}}
```

##### logBase 10 negative

**Provisions**: `model.Name{"hydra.core.lib.math.logBase.inheritsLogsSpecialCaseBehaviorInEachArgument"}`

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
              variable = model.Name{"hydra.core.lib.math.logBase"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 10.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -1.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### logBase negative 10

**Provisions**: `model.Name{"hydra.core.lib.math.logBase.inheritsLogsSpecialCaseBehaviorInEachArgument"}`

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
              variable = model.Name{"hydra.core.lib.math.logBase"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = -1.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 10.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### logBase 10 NaN

**Provisions**: `model.Name{"hydra.core.lib.math.logBase.inheritsLogsSpecialCaseBehaviorInEachArgument"}`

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
              variable = model.Name{"hydra.core.lib.math.logBase"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 10.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = NaN:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### logBase 10 +Inf

**Provisions**: `model.Name{"hydra.core.lib.math.logBase.inheritsLogsSpecialCaseBehaviorInEachArgument"}`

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
              variable = model.Name{"hydra.core.lib.math.logBase"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 10.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = Infinity:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = Infinity:float64}}}
```

##### logBase 10 -Inf

**Provisions**: `model.Name{"hydra.core.lib.math.logBase.inheritsLogsSpecialCaseBehaviorInEachArgument"}`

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
              variable = model.Name{"hydra.core.lib.math.logBase"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 10.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -Infinity:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### logBase NaN 10

**Provisions**: `model.Name{"hydra.core.lib.math.logBase.inheritsLogsSpecialCaseBehaviorInEachArgument"}`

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
              variable = model.Name{"hydra.core.lib.math.logBase"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = NaN:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 10.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### logBase +Inf 10

**Provisions**: `model.Name{"hydra.core.lib.math.logBase.inheritsLogsSpecialCaseBehaviorInEachArgument"}`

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
              variable = model.Name{"hydra.core.lib.math.logBase"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = Infinity:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 10.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

##### logBase -Inf 10

**Provisions**: `model.Name{"hydra.core.lib.math.logBase.inheritsLogsSpecialCaseBehaviorInEachArgument"}`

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
              variable = model.Name{"hydra.core.lib.math.logBase"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = -Infinity:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 10.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```
