<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.math / polymorphic numeric dispatch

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

### polymorphic numeric dispatch

#### add

##### float64

**Provisions**: `model.Name{"hydra.core.lib.math.add.wrapsOrRoundsPerType"}`

```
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
              variable = model.Name{"hydra.core.lib.math.add"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.5:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 4.0:float64}}}
```

##### int64

**Provisions**: `model.Name{"hydra.core.lib.math.add.wrapsOrRoundsPerType"}`

```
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
              variable = model.Name{"hydra.core.lib.math.add"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int64 = 1000000000000:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 1:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 1000000000001:int64}}}
```

##### bigint

**Provisions**: `model.Name{"hydra.core.lib.math.add.wrapsOrRoundsPerType"}`

```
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
              variable = model.Name{"hydra.core.lib.math.add"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  bigint = 100000000000000000000:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 1:bigint}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 100000000000000000001:bigint}}}
```

#### sub

##### float64

**Provisions**: `model.Name{"hydra.core.lib.math.sub.wrapsOrRoundsPerType"}`

```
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
              variable = model.Name{"hydra.core.lib.math.sub"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 5.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.5:float64}}}
```

##### int64

**Provisions**: `model.Name{"hydra.core.lib.math.sub.wrapsOrRoundsPerType"}`

```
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
              variable = model.Name{"hydra.core.lib.math.sub"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int64 = 1000000000001:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 1:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 1000000000000:int64}}}
```

##### bigint

**Provisions**: `model.Name{"hydra.core.lib.math.sub.wrapsOrRoundsPerType"}`

```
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
              variable = model.Name{"hydra.core.lib.math.sub"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  bigint = 100000000000000000001:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 1:bigint}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 100000000000000000000:bigint}}}
```

#### mul

##### float64

**Provisions**: `model.Name{"hydra.core.lib.math.mul.wrapsOrRoundsPerType"}`

```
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
              variable = model.Name{"hydra.core.lib.math.mul"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 2.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 5.0:float64}}}
```

##### int64

**Provisions**: `model.Name{"hydra.core.lib.math.mul.wrapsOrRoundsPerType"}`

```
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
              variable = model.Name{"hydra.core.lib.math.mul"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int64 = 1000000:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 1000000:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 1000000000000:int64}}}
```

##### bigint

**Provisions**: `model.Name{"hydra.core.lib.math.mul.wrapsOrRoundsPerType"}`

```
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
              variable = model.Name{"hydra.core.lib.math.mul"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  bigint = 10000000000:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 10000000000:bigint}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 100000000000000000000:bigint}}}
```

#### negate

##### float64

**Provisions**: `model.Name{"hydra.core.lib.math.negate.arithmeticNegationPerType"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.negate"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -2.5:float64}}}
```

##### int64

**Provisions**: `model.Name{"hydra.core.lib.math.negate.arithmeticNegationPerType"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.negate"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 1000000000000:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = -1000000000000:int64}}}
```

##### bigint

**Provisions**: `model.Name{"hydra.core.lib.math.negate.arithmeticNegationPerType"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.negate"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 100000000000000000000:bigint}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = -100000000000000000000:bigint}}}
```
