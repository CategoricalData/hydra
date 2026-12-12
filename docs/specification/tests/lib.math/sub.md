<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.math / sub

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

### sub

#### wrapsOrRoundsPerType

##### i8 nominal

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
                  int8 = 10:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 3:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 7:int8}}}
```

##### i16 nominal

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
                  int16 = 10:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 3:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 7:int16}}}
```

##### i32 nominal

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
                  int32 = 10:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}}
```

##### i64 nominal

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
                  int64 = 10:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 3:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 7:int64}}}
```

##### u8 nominal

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
                  uint8 = 10:uint8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 3:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 7:uint8}}}
```

##### u16 nominal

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
                  uint16 = 10:uint16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 3:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 7:uint16}}}
```

##### u32 nominal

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
                  uint32 = 10:uint32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 3:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 7:uint32}}}
```

##### u64 nominal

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
                  uint64 = 10:uint64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 3:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 7:uint64}}}
```

##### big nominal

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
                  bigint = 10:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 3:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 7:bigint}}}
```

##### f64 nominal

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
                  float64 = 5.5:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.25:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.25:float64}}}
```

##### f32 nominal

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
                  float32 = 5.5:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 2.25:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 3.25:float32}}}
```

#### boundaryWraparoundAndIeeeSpecialValues

##### i8 wrap min

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int8 = -128:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 1:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 127:int8}}}
```

##### i8 neg min

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int8 = 0:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = -128:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -128:int8}}}
```

##### i8 wrap max

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int8 = 127:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = -1:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -128:int8}}}
```

##### i16 wrap min

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int16 = -32768:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 1:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 32767:int16}}}
```

##### i16 neg min

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int16 = 0:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = -32768:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = -32768:int16}}}
```

##### i16 wrap max

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int16 = 32767:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = -1:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = -32768:int16}}}
```

##### i32 wrap min

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int32 = -2147483648:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 1:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2147483647:int32}}}
```

##### i32 neg min

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int32 = 0:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = -2147483648:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -2147483648:int32}}}
```

##### i32 wrap max

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int32 = 2147483647:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = -1:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -2147483648:int32}}}
```

##### i64 wrap min

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int64 = -9223372036854775808:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 1:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 9223372036854775807:int64}}}
```

##### i64 neg min

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int64 = 0:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = -9223372036854775808:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = -9223372036854775808:int64}}}
```

##### i64 wrap max

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int64 = 9223372036854775807:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = -1:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = -9223372036854775808:int64}}}
```

##### u8 wrap zero

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  uint8 = 0:uint8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 1:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 255:uint8}}}
```

##### u8 wrap below

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  uint8 = 3:uint8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 5:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 254:uint8}}}
```

##### u16 wrap zero

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  uint16 = 0:uint16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 1:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 65535:uint16}}}
```

##### u16 wrap below

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  uint16 = 3:uint16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 5:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 65534:uint16}}}
```

##### u32 wrap zero

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  uint32 = 0:uint32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 1:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 4294967295:uint32}}}
```

##### u32 wrap below

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  uint32 = 3:uint32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 5:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 4294967294:uint32}}}
```

##### u64 wrap zero

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  uint64 = 0:uint64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 1:uint64}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 18446744073709551615:uint64}}}
```

##### u64 wrap below

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  uint64 = 3:uint64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 5:uint64}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 18446744073709551614:uint64}}}
```

##### big negative

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  bigint = 0:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 18446744073709551616:bigint}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = -18446744073709551616:bigint}}}
```

##### big large

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  bigint = 1267650600228229401496703205376:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 1:bigint}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 1267650600228229401496703205375:bigint}}}
```

##### f64 inf-inf

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  float64 = Infinity:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = Infinity:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### f64 x minus x

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  float64 = 1.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

##### f64 negzero

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  float64 = -0.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.0:float64}}}
```

##### f64 poszero

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  float64 = 0.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

##### f64 nan

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  float64 = NaN:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = NaN:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### f32 tie-even

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  float32 = 1.6777218e7:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 1.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 1.6777216e7:float32}}}
```

##### f32 inf-inf

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  float32 = Infinity:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = Infinity:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = NaN:float32}}}
```

##### f32 x minus x

**Provisions**: `model.Name{"hydra.core.lib.math.sub.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  float32 = 1.0:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 1.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 0.0:float32}}}
```
