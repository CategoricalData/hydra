<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.math / signum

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

### signum

#### signPerType

##### i8 min

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = -128:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -1:int8}}}
```

##### i8 zero

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 0:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 0:int8}}}
```

##### i8 max

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 127:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 1:int8}}}
```

##### i16 min

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = -32768:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = -1:int16}}}
```

##### i16 zero

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 0:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 0:int16}}}
```

##### i16 max

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 32767:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 1:int16}}}
```

##### i32 min

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = -2147483648:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}}
```

##### i32 zero

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 0:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}
```

##### i32 max

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 2147483647:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}
```

##### i64 min

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = -9223372036854775808:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = -1:int64}}}
```

##### i64 zero

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 0:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 0:int64}}}
```

##### i64 max

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 9223372036854775807:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 1:int64}}}
```

##### u8 zero

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 0:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 0:uint8}}}
```

##### u8 one

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 1:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 1:uint8}}}
```

##### u8 max

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 255:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 1:uint8}}}
```

##### u16 zero

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 0:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 0:uint16}}}
```

##### u16 one

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 1:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 1:uint16}}}
```

##### u16 max

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 65535:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 1:uint16}}}
```

##### u32 zero

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 0:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 0:uint32}}}
```

##### u32 one

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 1:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 1:uint32}}}
```

##### u32 max

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 4294967295:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 1:uint32}}}
```

##### u64 zero

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 0:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 0:uint64}}}
```

##### u64 one

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 1:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 1:uint64}}}
```

##### u64 max

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 18446744073709551615:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 1:uint64}}}
```

##### big neg

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = -1267650600228229401496703205376:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = -1:bigint}}}
```

##### big zero

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 0:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 0:bigint}}}
```

##### big pos

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 1267650600228229401496703205376:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 1:bigint}}}
```

##### f64 pos

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0:float64}}}
```

##### f64 neg

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -3.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -1.0:float64}}}
```

##### f64 posinf

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = Infinity:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0:float64}}}
```

##### f64 neginf

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -Infinity:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -1.0:float64}}}
```

##### f32 pos

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 3.5:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 1.0:float32}}}
```

##### f32 neg

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = -3.5:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = -1.0:float32}}}
```

##### f32 posinf

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = Infinity:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 1.0:float32}}}
```

##### f32 neginf

**Provisions**: `model.Name{"hydra.core.lib.math.signum.signPerType"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = -Infinity:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = -1.0:float32}}}
```

#### preservesSignedZeroAndNan

##### f64 poszero

**Provisions**: `model.Name{"hydra.core.lib.math.signum.preservesSignedZeroAndNan"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

##### f64 negzero

**Provisions**: `model.Name{"hydra.core.lib.math.signum.preservesSignedZeroAndNan"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.0:float64}}}
```

##### f64 nan

**Provisions**: `model.Name{"hydra.core.lib.math.signum.preservesSignedZeroAndNan"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = NaN:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

##### f32 poszero

**Provisions**: `model.Name{"hydra.core.lib.math.signum.preservesSignedZeroAndNan"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 0.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 0.0:float32}}}
```

##### f32 negzero

**Provisions**: `model.Name{"hydra.core.lib.math.signum.preservesSignedZeroAndNan"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = -0.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = -0.0:float32}}}
```

##### f32 nan

**Provisions**: `model.Name{"hydra.core.lib.math.signum.preservesSignedZeroAndNan"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.signum"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = NaN:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = NaN:float32}}}
```
