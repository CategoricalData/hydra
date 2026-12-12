<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.math / mul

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

### mul

#### wrapsOrRoundsPerType

##### i8 nominal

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
                  int8 = 6:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 7:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 42:int8}}}
```

##### i16 nominal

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
                  int16 = 6:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 7:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 42:int16}}}
```

##### i32 nominal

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
                  int32 = 6:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 7:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

##### i64 nominal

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
                  int64 = 6:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 7:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 42:int64}}}
```

##### u8 nominal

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
                  uint8 = 6:uint8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 7:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 42:uint8}}}
```

##### u16 nominal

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
                  uint16 = 6:uint16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 7:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 42:uint16}}}
```

##### u32 nominal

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
                  uint32 = 6:uint32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 7:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 42:uint32}}}
```

##### u64 nominal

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
                  uint64 = 6:uint64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 7:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 42:uint64}}}
```

##### big nominal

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
                  bigint = 6:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 7:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 42:bigint}}}
```

##### f64 nominal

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
                  float64 = 1.5:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.0:float64}}}
```

##### f64 round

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
                  float64 = 0.1:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.1:float64}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0000000000000002e-2:float64}}}
```

##### f32 nominal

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
                  float32 = 1.5:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 2.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 3.0:float32}}}
```

#### boundaryWraparoundAndIeeeSpecialValues

##### i8 min*neg1

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int8 = -128:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = -1:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -128:int8}}}
```

##### i8 max*2

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int8 = 127:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 2:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -2:int8}}}
```

##### i8 min*2

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int8 = -128:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 2:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 0:int8}}}
```

##### i8 max*max

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int8 = 127:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 127:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 1:int8}}}
```

##### i16 min*neg1

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int16 = -32768:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = -1:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = -32768:int16}}}
```

##### i16 max*2

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int16 = 32767:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 2:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = -2:int16}}}
```

##### i16 min*2

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int16 = -32768:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 2:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 0:int16}}}
```

##### i16 max*max

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int16 = 32767:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 32767:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 1:int16}}}
```

##### i32 min*neg1

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int32 = -2147483648:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = -1:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -2147483648:int32}}}
```

##### i32 max*2

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int32 = 2147483647:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 2:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -2:int32}}}
```

##### i32 min*2

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int32 = -2147483648:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 2:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}
```

##### i32 max*max

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int32 = 2147483647:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 2147483647:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}
```

##### i64 min*neg1

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int64 = -9223372036854775808:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = -1:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = -9223372036854775808:int64}}}
```

##### i64 max*2

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int64 = 9223372036854775807:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 2:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = -2:int64}}}
```

##### i64 min*2

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int64 = -9223372036854775808:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 2:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 0:int64}}}
```

##### i64 max*max

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  int64 = 9223372036854775807:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 9223372036854775807:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 1:int64}}}
```

##### u8 max*2

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  uint8 = 255:uint8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 2:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 254:uint8}}}
```

##### u8 max*max

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  uint8 = 255:uint8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 255:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 1:uint8}}}
```

##### u8 half*half

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  uint8 = 16:uint8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 16:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 0:uint8}}}
```

##### u16 max*2

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  uint16 = 65535:uint16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 2:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 65534:uint16}}}
```

##### u16 max*max

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  uint16 = 65535:uint16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 65535:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 1:uint16}}}
```

##### u16 half*half

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  uint16 = 256:uint16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 256:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 0:uint16}}}
```

##### u32 max*2

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  uint32 = 4294967295:uint32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 2:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 4294967294:uint32}}}
```

##### u32 max*max

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  uint32 = 4294967295:uint32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 4294967295:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 1:uint32}}}
```

##### u32 half*half

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  uint32 = 65536:uint32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 65536:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 0:uint32}}}
```

##### u64 max*2

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  uint64 = 18446744073709551615:uint64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 2:uint64}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 18446744073709551614:uint64}}}
```

##### u64 max*max

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  uint64 = 18446744073709551615:uint64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 18446744073709551615:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 1:uint64}}}
```

##### u64 half*half

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  uint64 = 4294967296:uint64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 4294967296:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 0:uint64}}}
```

##### big exact 2^64

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  bigint = 4294967296:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 4294967296:bigint}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 18446744073709551616:bigint}}}
```

##### big neg large

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  bigint = -1125899906842624:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 1125899906842624:bigint}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = -1267650600228229401496703205376:bigint}}}
```

##### f64 overflow

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  float64 = 1.0e200:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0e200:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = Infinity:float64}}}
```

##### f64 underflow

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  float64 = 1.0e-200:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0e-200:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

##### f64 underflow neg

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  float64 = -1.0e-200:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0e-200:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.0:float64}}}
```

##### f64 inf*zero

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  float64 = Infinity:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### f64 negzero

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  float64 = -1.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.0:float64}}}
```

##### f64 nan

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  float64 = NaN:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### f32 round down

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  float32 = 1.6777215e7:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 1.6777215e7:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 2.8147494e14:float32}}}
```

##### f32 overflow

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  float32 = 1.0e20:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 1.0e20:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = Infinity:float32}}}
```

##### f32 underflow

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  float32 = 1.0e-30:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 1.0e-30:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 0.0:float32}}}
```

##### f32 negzero

**Provisions**: `model.Name{"hydra.core.lib.math.mul.boundaryWraparoundAndIeeeSpecialValues"}`

```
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
                  float32 = -1.0:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 0.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = -0.0:float32}}}
```
