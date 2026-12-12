<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.math / add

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

### add

#### wrapsOrRoundsPerType

##### i8 nominal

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
                  int8 = 3:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 4:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 7:int8}}}
```

##### i16 nominal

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
                  int16 = 3:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 4:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 7:int16}}}
```

##### i32 nominal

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
                  int32 = 3:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 4:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}}
```

##### i64 nominal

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
                  int64 = 3:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 4:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 7:int64}}}
```

##### u8 nominal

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
                  uint8 = 3:uint8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 4:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 7:uint8}}}
```

##### u16 nominal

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
                  uint16 = 3:uint16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 4:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 7:uint16}}}
```

##### u32 nominal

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
                  uint32 = 3:uint32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 4:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 7:uint32}}}
```

##### u64 nominal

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
                  uint64 = 3:uint64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 4:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 7:uint64}}}
```

##### big nominal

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
                  bigint = 3:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 4:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 7:bigint}}}
```

##### f64 nominal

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
              float64 = 2.25:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.75:float64}}}
```

##### f64 classic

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
                  float64 = 0.1:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.2:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.30000000000000004:float64}}}
```

##### f32 nominal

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
                  float32 = 1.5:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 2.25:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 3.75:float32}}}
```

##### f32 classic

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
                  float32 = 0.1:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 0.2:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 0.3:float32}}}
```

#### boundaryWraparoundAndIeeeSpecialValues

##### i8 wrap max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int8 = 127:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 1:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -128:int8}}}
```

##### i8 wrap min

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int8 = -128:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = -1:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 127:int8}}}
```

##### i8 max+max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int8 = 127:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 127:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -2:int8}}}
```

##### i8 min+min

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int8 = -128:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = -128:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 0:int8}}}
```

##### i16 wrap max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int16 = 32767:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 1:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = -32768:int16}}}
```

##### i16 wrap min

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int16 = -32768:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = -1:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 32767:int16}}}
```

##### i16 max+max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int16 = 32767:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 32767:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = -2:int16}}}
```

##### i16 min+min

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int16 = -32768:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = -32768:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 0:int16}}}
```

##### i32 wrap max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int32 = 2147483647:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 1:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -2147483648:int32}}}
```

##### i32 wrap min

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int32 = -2147483648:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = -1:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2147483647:int32}}}
```

##### i32 max+max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int32 = 2147483647:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 2147483647:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -2:int32}}}
```

##### i32 min+min

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int32 = -2147483648:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = -2147483648:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}
```

##### i64 wrap max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int64 = 9223372036854775807:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 1:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = -9223372036854775808:int64}}}
```

##### i64 wrap min

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int64 = -9223372036854775808:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = -1:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 9223372036854775807:int64}}}
```

##### i64 max+max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int64 = 9223372036854775807:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 9223372036854775807:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = -2:int64}}}
```

##### i64 min+min

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  int64 = -9223372036854775808:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = -9223372036854775808:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 0:int64}}}
```

##### u8 wrap max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  uint8 = 255:uint8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 1:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 0:uint8}}}
```

##### u8 max+max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  uint8 = 255:uint8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 255:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 254:uint8}}}
```

##### u8 zero identity

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  uint8 = 0:uint8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 255:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 255:uint8}}}
```

##### u16 wrap max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  uint16 = 65535:uint16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 1:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 0:uint16}}}
```

##### u16 max+max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  uint16 = 65535:uint16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 65535:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 65534:uint16}}}
```

##### u16 zero identity

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  uint16 = 0:uint16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 65535:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 65535:uint16}}}
```

##### u32 wrap max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  uint32 = 4294967295:uint32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 1:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 0:uint32}}}
```

##### u32 max+max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  uint32 = 4294967295:uint32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 4294967295:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 4294967294:uint32}}}
```

##### u32 zero identity

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  uint32 = 0:uint32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 4294967295:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 4294967295:uint32}}}
```

##### u64 wrap max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  uint64 = 18446744073709551615:uint64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 1:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 0:uint64}}}
```

##### u64 max+max

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  uint64 = 18446744073709551615:uint64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 18446744073709551615:uint64}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 18446744073709551614:uint64}}}
```

##### u64 zero identity

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  uint64 = 0:uint64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 18446744073709551615:uint64}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 18446744073709551615:uint64}}}
```

##### big past i64

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  bigint = 9223372036854775807:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 1:bigint}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 9223372036854775808:bigint}}}
```

##### big past u64

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  bigint = 18446744073709551615:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 1:bigint}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 18446744073709551616:bigint}}}
```

##### big cancel

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  bigint = -1267650600228229401496703205376:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 1267650600228229401496703205376:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 0:bigint}}}
```

##### f64 tie-even down

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  float64 = 9.007199254740992e15:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 9.007199254740992e15:float64}}}
```

##### f64 tie-even up

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  float64 = 9.007199254740994e15:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 9.007199254740996e15:float64}}}
```

##### f64 overflow

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  float64 = 1.7976931348623157e308:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.7976931348623157e308:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = Infinity:float64}}}
```

##### f64 inf+neginf

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  float64 = Infinity:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -Infinity:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### f64 nan

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  float64 = NaN:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### f64 zeros mixed

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  float64 = -0.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

##### f64 zeros neg

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  float64 = -0.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.0:float64}}}
```

##### f32 tie-even

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  float32 = 1.6777216e7:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 1.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 1.6777216e7:float32}}}
```

##### f32 exact step

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  float32 = 1.6777216e7:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 2.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 1.6777218e7:float32}}}
```

##### f32 overflow

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  float32 = 3.4028235e38:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 3.4028235e38:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = Infinity:float32}}}
```

##### f32 inf+neginf

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  float32 = Infinity:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = -Infinity:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = NaN:float32}}}
```

##### f32 zeros mixed

**Provisions**: `model.Name{"hydra.core.lib.math.add.boundaryWraparoundAndIeeeSpecialValues"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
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
                  float32 = -0.0:float32}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 0.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 0.0:float32}}}
```
