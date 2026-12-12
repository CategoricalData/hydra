<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.math / testsNonDivisibilityByTwo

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

### testsNonDivisibilityByTwo

#### i8 min

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = -128:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### i8 max

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 127:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### i8 zero

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 0:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### i8 neg

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = -1:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### i16 min

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = -32768:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### i16 max

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 32767:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### i16 zero

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 0:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### i16 neg

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = -1:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### i32 min

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = -2147483648:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### i32 max

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 2147483647:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### i32 zero

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 0:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### i32 neg

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = -1:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### i64 min

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = -9223372036854775808:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### i64 max

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 9223372036854775807:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### i64 zero

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 0:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### i64 neg

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = -1:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### u8 zero

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 0:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### u8 one

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 1:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### u8 max

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 255:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### u16 zero

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 0:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### u16 one

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 1:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### u16 max

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 65535:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### u32 zero

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 0:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### u32 one

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 1:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### u32 max

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 4294967295:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### u64 zero

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 0:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### u64 one

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 1:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### u64 max

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 18446744073709551615:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### big large

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 1267650600228229401496703205376:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### big large1

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 1267650600228229401496703205377:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### big neg

**Provisions**: `model.Name{"hydra.core.lib.math.odd.testsNonDivisibilityByTwo"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.odd"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = -3:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```
