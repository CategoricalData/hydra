<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.literals

Generated from the kernel test module `hydra.core.test.lib.literals` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/literals.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.reduction as reduction
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
```

## hydra.core.lib.literals primitives

### bigintToInt8

#### convertsInRange

##### positive

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToInt8.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToInt8"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 42:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 42:int8}}}
```

##### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToInt8.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToInt8"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = -42:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -42:int8}}}
```

#### wrapsTwosComplementOutOfRange

##### wraps at max int8 + 1

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToInt8.wrapsTwosComplementOutOfRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToInt8"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 128:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -128:int8}}}
```

##### wraps at -1 equivalent

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToInt8.wrapsTwosComplementOutOfRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToInt8"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 255:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -1:int8}}}
```

### bigintToInt16

#### convertsInRange

##### positive

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToInt16.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToInt16"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 1000:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 1000:int16}}}
```

##### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToInt16.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToInt16"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = -1000:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = -1000:int16}}}
```

#### wrapsTwosComplementOutOfRange

##### wraps at max int16 + 1

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToInt16.wrapsTwosComplementOutOfRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToInt16"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 32768:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = -32768:int16}}}
```

##### wraps at -1 equivalent

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToInt16.wrapsTwosComplementOutOfRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToInt16"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 65535:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = -1:int16}}}
```

### bigintToInt32

#### convertsInRange

##### positive

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToInt32.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToInt32"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 42:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

##### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToInt32.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToInt32"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = -42:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -42:int32}}}
```

##### zero

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToInt32.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToInt32"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 0:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}
```

#### wrapsTwosComplementOutOfRange

##### wraps at max int32 + 1

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToInt32.wrapsTwosComplementOutOfRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToInt32"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 2147483648:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -2147483648:int32}}}
```

##### wraps at -1 equivalent

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToInt32.wrapsTwosComplementOutOfRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToInt32"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 4294967295:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -1:int32}}}
```

### convertsInRange

#### positive

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToInt64.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToInt64"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 1000000:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 1000000:int64}}}
```

#### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToInt64.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToInt64"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = -1000000:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = -1000000:int64}}}
```

### convertsInRange

#### zero (bigint to uint8)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint8.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint8"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 0:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 0:uint8}}}
```

#### typical value (bigint to uint8)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint8.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint8"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 100:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 100:uint8}}}
```

#### wraps at 2^8 (bigint to uint8)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint8.wrapsModuloOutOfRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint8"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 256:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 0:uint8}}}
```

#### wraps negative (bigint to uint8)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint8.wrapsModuloOutOfRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint8"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = -1:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 255:uint8}}}
```

### convertsInRange

#### zero (bigint to uint16)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint16.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint16"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 0:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 0:uint16}}}
```

#### typical value (bigint to uint16)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint16.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint16"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 1000:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 1000:uint16}}}
```

#### wraps at 2^16 (bigint to uint16)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint16.wrapsModuloOutOfRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint16"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 65536:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 0:uint16}}}
```

#### wraps negative (bigint to uint16)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint16.wrapsModuloOutOfRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint16"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = -1:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 65535:uint16}}}
```

### convertsInRange

#### zero (bigint to uint32)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint32.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint32"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 0:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 0:uint32}}}
```

#### typical value (bigint to uint32)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint32.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint32"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 100000:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 100000:uint32}}}
```

#### wraps at 2^32 (bigint to uint32)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint32.wrapsModuloOutOfRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint32"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 4294967296:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 0:uint32}}}
```

#### wraps negative (bigint to uint32)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint32.wrapsModuloOutOfRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint32"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = -1:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 4294967295:uint32}}}
```

### convertsInRange

#### zero (bigint to uint64)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint64.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint64"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 0:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 0:uint64}}}
```

#### typical value (bigint to uint64)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint64.convertsInRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint64"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 1000000:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 1000000:uint64}}}
```

#### wraps at 2^64 (bigint to uint64)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint64.wrapsModuloOutOfRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint64"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 18446744073709551616:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 0:uint64}}}
```

#### wraps negative (bigint to uint64)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToUint64.wrapsModuloOutOfRange"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToUint64"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = -1:bigint}}}}})
expected: print.model.term
  model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 18446744073709551615:uint64}}}
```

### losslessConversion

#### positive (int8 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.int8ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.int8ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 42:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 42:bigint}}}
```

#### negative (int8 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.int8ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.int8ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = -42:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = -42:bigint}}}
```

#### max value (int8 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.int8ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.int8ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 127:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 127:bigint}}}
```

#### min value (int8 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.int8ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.int8ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = -128:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = -128:bigint}}}
```

### losslessConversion

#### positive (int16 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.int16ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.int16ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 1000:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 1000:bigint}}}
```

#### negative (int16 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.int16ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.int16ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = -1000:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = -1000:bigint}}}
```

### losslessConversion

#### positive (int32 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.int32ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.int32ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 42:bigint}}}
```

#### negative (int32 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.int32ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.int32ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = -42:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = -42:bigint}}}
```

#### zero (int32 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.int32ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.int32ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 0:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 0:bigint}}}
```

### losslessConversion

#### positive (int64 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.int64ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.int64ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 1000000:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 1000000:bigint}}}
```

#### negative (int64 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.int64ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.int64ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = -1000000:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = -1000000:bigint}}}
```

### losslessConversion

#### zero (uint8 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.uint8ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.uint8ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 0:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 0:bigint}}}
```

#### max value (uint8 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.uint8ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.uint8ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 255:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 255:bigint}}}
```

### losslessConversion

#### zero (uint16 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.uint16ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.uint16ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 0:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 0:bigint}}}
```

#### typical value (uint16 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.uint16ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.uint16ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 1000:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 1000:bigint}}}
```

### losslessConversion

#### zero (uint32 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.uint32ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.uint32ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 0:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 0:bigint}}}
```

#### typical value (uint32 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.uint32ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.uint32ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 100000:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 100000:bigint}}}
```

### losslessConversion

#### zero (uint64 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.uint64ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.uint64ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 0:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 0:bigint}}}
```

#### typical value (uint64 to bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.uint64ToBigint.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.uint64ToBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 1000000:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 1000000:bigint}}}
```

### losslessWidening

#### positive

**Provisions**: `model.Name{"hydra.core.lib.literals.float32ToFloat64.losslessWidening"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float32ToFloat64"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 2.5:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 2.5:float64}}}
```

#### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.float32ToFloat64.losslessWidening"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float32ToFloat64"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = -2.5:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -2.5:float64}}}
```

#### zero

**Provisions**: `model.Name{"hydra.core.lib.literals.float32ToFloat64.losslessWidening"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float32ToFloat64"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 0.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

### convertsExactlyRepresentableValues

#### positive (float64 to float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.float64ToFloat32.convertsExactlyRepresentableValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float64ToFloat32"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 2.5:float32}}}
```

#### negative (float64 to float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.float64ToFloat32.convertsExactlyRepresentableValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float64ToFloat32"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -2.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = -2.5:float32}}}
```

#### zero (float64 to float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.float64ToFloat32.convertsExactlyRepresentableValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float64ToFloat32"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 0.0:float32}}}
```

### losslessConversion

#### positive (bigint to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToDecimal.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 42:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 42}}
```

#### negative (bigint to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToDecimal.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = -42:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = -42}}
```

#### zero (bigint to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.bigintToDecimal.losslessConversion"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.bigintToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 0:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 0}}
```

### decimalToBigint

#### convertsWholeNumbers

##### positive whole

**Provisions**: `model.Name{"hydra.core.lib.literals.decimalToBigint.convertsWholeNumbers"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.decimalToBigint"}},
        argument = model.Term{literal = model.Literal{decimal = 42}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 42:bigint}}}
```

##### negative whole

**Provisions**: `model.Name{"hydra.core.lib.literals.decimalToBigint.convertsWholeNumbers"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.decimalToBigint"}},
        argument = model.Term{literal = model.Literal{decimal = -42}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = -42:bigint}}}
```

##### zero

**Provisions**: `model.Name{"hydra.core.lib.literals.decimalToBigint.convertsWholeNumbers"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.decimalToBigint"}},
        argument = model.Term{literal = model.Literal{decimal = 0}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 0:bigint}}}
```

#### truncatesFractionTowardZero

##### round down

**Provisions**: `model.Name{"hydra.core.lib.literals.decimalToBigint.truncatesFractionTowardZero"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.decimalToBigint"}},
        argument = model.Term{literal = model.Literal{decimal = 42.3}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 42:bigint}}}
```

##### round up

**Provisions**: `model.Name{"hydra.core.lib.literals.decimalToBigint.truncatesFractionTowardZero"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.decimalToBigint"}},
        argument = model.Term{literal = model.Literal{decimal = 42.7}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 43:bigint}}}
```

### convertsExactlyRepresentableValues

#### zero (decimal to float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.decimalToFloat32.convertsExactlyRepresentableValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.decimalToFloat32"}},
        argument = model.Term{literal = model.Literal{decimal = 0}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 0.0:float32}}}
```

#### positive whole (decimal to float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.decimalToFloat32.convertsExactlyRepresentableValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.decimalToFloat32"}},
        argument = model.Term{literal = model.Literal{decimal = 2}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 2.0:float32}}}
```

#### negative whole (decimal to float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.decimalToFloat32.convertsExactlyRepresentableValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.decimalToFloat32"}},
        argument = model.Term{literal = model.Literal{decimal = -2}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = -2.0:float32}}}
```

### convertsExactlyRepresentableValues

#### zero (decimal to float64)

**Provisions**: `model.Name{"hydra.core.lib.literals.decimalToFloat64.convertsExactlyRepresentableValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.decimalToFloat64"}},
        argument = model.Term{literal = model.Literal{decimal = 0}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

#### positive whole (decimal to float64)

**Provisions**: `model.Name{"hydra.core.lib.literals.decimalToFloat64.convertsExactlyRepresentableValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.decimalToFloat64"}},
        argument = model.Term{literal = model.Literal{decimal = 2}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 2.0:float64}}}
```

#### negative whole (decimal to float64)

**Provisions**: `model.Name{"hydra.core.lib.literals.decimalToFloat64.convertsExactlyRepresentableValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.decimalToFloat64"}},
        argument = model.Term{literal = model.Literal{decimal = -2}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -2.0:float64}}}
```

### float32ToDecimal

#### convertsExactlyRepresentableValues

##### zero (float32 to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.float32ToDecimal.convertsExactlyRepresentableValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float32ToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 0.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 0}}
```

##### positive whole (float32 to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.float32ToDecimal.convertsExactlyRepresentableValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float32ToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 2.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 2}}
```

##### negative whole (float32 to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.float32ToDecimal.convertsExactlyRepresentableValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float32ToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = -2.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = -2}}
```

#### convertsToMinimalScale

##### small fraction (float32 to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.float32ToDecimal.convertsToMinimalScale"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float32ToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 0.1:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 0.1}}
```

##### exponential small (float32 to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.float32ToDecimal.convertsToMinimalScale"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float32ToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 1.0e-5:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 0.00001}}
```

##### large whole (float32 to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.float32ToDecimal.convertsToMinimalScale"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float32ToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 1.0e16:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 10000000000000000}}
```

### float64ToDecimal

#### convertsExactlyRepresentableValues

##### zero (float64 to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.float64ToDecimal.convertsExactlyRepresentableValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float64ToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 0}}
```

##### positive whole (float64 to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.float64ToDecimal.convertsExactlyRepresentableValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float64ToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 2}}
```

##### negative whole (float64 to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.float64ToDecimal.convertsExactlyRepresentableValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float64ToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -2.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = -2}}
```

#### convertsToMinimalScale

##### exponential small (float64 to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.float64ToDecimal.convertsToMinimalScale"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float64ToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0e-5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 0.00001}}
```

##### exponential small 2 (float64 to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.float64ToDecimal.convertsToMinimalScale"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float64ToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.0e-4:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 0.0002}}
```

##### exponential small 3 (float64 to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.float64ToDecimal.convertsToMinimalScale"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float64ToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0e-6:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 0.000001}}
```

##### large whole (float64 to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.float64ToDecimal.convertsToMinimalScale"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float64ToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0e16:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 10000000000000000}}
```

##### whole with trailing zero (float64 to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.float64ToDecimal.convertsToMinimalScale"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float64ToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 100.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 100}}
```

##### subnormal (float64 to decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.float64ToDecimal.convertsToMinimalScale"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.float64ToDecimal"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 5.0e-324:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 5.0e-324}}
```

### rendersCanonicalDecimal

#### zero (decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.printDecimal.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printDecimal"}},
        argument = model.Term{literal = model.Literal{decimal = 0}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "0"}}
```

#### positive whole (decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.printDecimal.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printDecimal"}},
        argument = model.Term{literal = model.Literal{decimal = 42}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "42"}}
```

#### negative whole (decimal)

**Provisions**: `model.Name{"hydra.core.lib.literals.printDecimal.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printDecimal"}},
        argument = model.Term{literal = model.Literal{decimal = -42}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "-42"}}
```

#### positive fraction

**Provisions**: `model.Name{"hydra.core.lib.literals.printDecimal.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printDecimal"}},
        argument = model.Term{literal = model.Literal{decimal = 3.14}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "3.14"}}
```

#### negative fraction

**Provisions**: `model.Name{"hydra.core.lib.literals.printDecimal.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printDecimal"}},
        argument = model.Term{literal = model.Literal{decimal = -2.5}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "-2.5"}}
```

### parseDecimal

#### parsesValidLiterals

##### positive

**Provisions**: `model.Name{"hydra.core.lib.literals.parseDecimal.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseDecimal"}},
        argument = model.Term{literal = model.Literal{string = "3.14"}}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{decimal = 3.14}}}
```

##### zero

**Provisions**: `model.Name{"hydra.core.lib.literals.parseDecimal.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseDecimal"}},
        argument = model.Term{literal = model.Literal{string = "0"}}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{decimal = 0}}}
```

##### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.parseDecimal.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseDecimal"}},
        argument = model.Term{literal = model.Literal{string = "-42"}}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{decimal = -42}}}
```

#### noneOnInvalidInput

##### invalid

**Provisions**: `model.Name{"hydra.core.lib.literals.parseDecimal.noneOnInvalidInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseDecimal"}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### rendersCanonicalDecimal

#### positive (int8)

**Provisions**: `model.Name{"hydra.core.lib.literals.printInt8.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printInt8"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 42:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "42"}}
```

#### negative (int8)

**Provisions**: `model.Name{"hydra.core.lib.literals.printInt8.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printInt8"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = -42:int8}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "-42"}}
```

### rendersCanonicalDecimal

#### positive (int16)

**Provisions**: `model.Name{"hydra.core.lib.literals.printInt16.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printInt16"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 1000:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "1000"}}
```

#### negative (int16)

**Provisions**: `model.Name{"hydra.core.lib.literals.printInt16.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printInt16"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = -1000:int16}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "-1000"}}
```

### rendersCanonicalDecimal

#### positive (int32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printInt32.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printInt32"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "42"}}
```

#### negative (int32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printInt32.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printInt32"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = -42:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "-42"}}
```

#### zero (int32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printInt32.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printInt32"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 0:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "0"}}
```

### rendersCanonicalDecimal

#### positive (int64)

**Provisions**: `model.Name{"hydra.core.lib.literals.printInt64.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printInt64"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 1000000:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "1000000"}}
```

#### negative (int64)

**Provisions**: `model.Name{"hydra.core.lib.literals.printInt64.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printInt64"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = -1000000:int64}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "-1000000"}}
```

### rendersCanonicalDecimal

#### zero (uint8)

**Provisions**: `model.Name{"hydra.core.lib.literals.printUint8.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printUint8"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 0:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "0"}}
```

#### max value (uint8)

**Provisions**: `model.Name{"hydra.core.lib.literals.printUint8.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printUint8"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 255:uint8}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "255"}}
```

### rendersCanonicalDecimal

#### zero (uint16)

**Provisions**: `model.Name{"hydra.core.lib.literals.printUint16.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printUint16"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 0:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "0"}}
```

#### typical value (uint16)

**Provisions**: `model.Name{"hydra.core.lib.literals.printUint16.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printUint16"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 1000:uint16}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "1000"}}
```

### rendersCanonicalDecimal

#### zero (uint32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printUint32.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printUint32"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 0:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "0"}}
```

#### typical value (uint32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printUint32.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printUint32"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 100000:uint32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "100000"}}
```

### rendersCanonicalDecimal

#### zero (uint64)

**Provisions**: `model.Name{"hydra.core.lib.literals.printUint64.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printUint64"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 0:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "0"}}
```

#### typical value (uint64)

**Provisions**: `model.Name{"hydra.core.lib.literals.printUint64.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printUint64"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 1000000:uint64}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "1000000"}}
```

### rendersCanonicalDecimal

#### positive (bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.printBigint.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 42:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "42"}}
```

#### negative (bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.printBigint.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = -42:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "-42"}}
```

#### zero (bigint)

**Provisions**: `model.Name{"hydra.core.lib.literals.printBigint.rendersCanonicalDecimal"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printBigint"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 0:bigint}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "0"}}
```

### rendersRoundTrippableRepresentation

#### positive (float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat32.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat32"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 3.14:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "3.14"}}
```

#### negative (float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat32.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat32"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = -2.5:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "-2.5"}}
```

#### zero (float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat32.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat32"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 0.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "0.0"}}
```

#### negative zero (float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat32.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat32"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = -0.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "-0.0"}}
```

#### small positive (float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat32.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat32"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 5.0e-2:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "5.0e-2"}}
```

#### small positive 2 (float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat32.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat32"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 3.0e-2:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "3.0e-2"}}
```

#### very small (float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat32.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat32"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 1.0e-3:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "1.0e-3"}}
```

#### normal decimal (float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat32.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat32"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 0.1:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "0.1"}}
```

#### notation boundary below (float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat32.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat32"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 9999999.0:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "9999999.0"}}
```

#### notation boundary at (float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat32.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat32"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 1.0e7:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "1.0e7"}}
```

#### subnormal (float32)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat32.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat32"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 1.0e-45:float32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "1.0e-45"}}
```

### rendersRoundTrippableRepresentation

#### positive (float64)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat64.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat64"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.14159:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "3.14159"}}
```

#### zero (float64)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat64.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat64"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "0.0"}}
```

#### negative zero (float64)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat64.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat64"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "-0.0"}}
```

#### small positive (float64)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat64.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat64"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 5.0e-2:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "5.0e-2"}}
```

#### small positive 2 (float64)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat64.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat64"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.0e-2:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "3.0e-2"}}
```

#### very small (float64)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat64.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat64"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0e-3:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "1.0e-3"}}
```

#### normal decimal (float64)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat64.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat64"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.1:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "0.1"}}
```

#### notation boundary below (float64)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat64.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat64"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 9999999.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "9999999.0"}}
```

#### notation boundary at (float64)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat64.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat64"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0e7:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "1.0e7"}}
```

#### subnormal (float64)

**Provisions**: `model.Name{"hydra.core.lib.literals.printFloat64.rendersRoundTrippableRepresentation"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printFloat64"}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 5.0e-324:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "5.0e-324"}}
```

### rendersLowercaseLiterals

#### true

**Provisions**: `model.Name{"hydra.core.lib.literals.printBoolean.rendersLowercaseLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printBoolean"}},
        argument = model.Term{literal = model.Literal{boolean = true}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "true"}}
```

#### false

**Provisions**: `model.Name{"hydra.core.lib.literals.printBoolean.rendersLowercaseLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printBoolean"}},
        argument = model.Term{literal = model.Literal{boolean = false}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "false"}}
```

### printString

#### quotesAndPassesThroughPlainCharacters

##### simple

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.quotesAndPassesThroughPlainCharacters"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"hello\""}}
```

##### empty

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.quotesAndPassesThroughPlainCharacters"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = ""}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"\""}}
```

#### escapesNonAsciiAsDecimalCodes

##### latin accented

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.escapesNonAsciiAsDecimalCodes"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = "café"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"caf\\233\""}}
```

##### greek lambda

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.escapesNonAsciiAsDecimalCodes"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = "λ"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"\\955\""}}
```

##### mixed ascii and non-ascii

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.escapesNonAsciiAsDecimalCodes"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = "AéB"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"A\\233B\""}}
```

#### escapesNamedControlCharacters

##### tab

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.escapesNamedControlCharacters"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = "\t"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"\\t\""}}
```

##### newline

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.escapesNamedControlCharacters"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = "\n"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"\\n\""}}
```

##### carriage return

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.escapesNamedControlCharacters"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = "\r"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"\\r\""}}
```

##### backslash

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.escapesNamedControlCharacters"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = "\\"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"\\\\\""}}
```

##### double quote

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.escapesNamedControlCharacters"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = "\""}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"\\\"\""}}
```

##### null

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.escapesNamedControlCharacters"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = "\u0000"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"\\NUL\""}}
```

##### bell

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.escapesNamedControlCharacters"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = "\u0007"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"\\a\""}}
```

##### backspace

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.escapesNamedControlCharacters"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = "\b"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"\\b\""}}
```

##### form feed

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.escapesNamedControlCharacters"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = "\f"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"\\f\""}}
```

##### vertical tab

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.escapesNamedControlCharacters"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = "\u000b"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"\\v\""}}
```

##### delete

**Provisions**: `model.Name{"hydra.core.lib.literals.printString.escapesNamedControlCharacters"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.printString"}},
        argument = model.Term{literal = model.Literal{string = ""}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "\"\\DEL\""}}
```

### parseInt8

#### parsesValidLiterals

##### positive

**Provisions**: `model.Name{"hydra.core.lib.literals.parseInt8.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseInt8"}},
        argument = model.Term{literal = model.Literal{string = "42"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 42:int8}}}}
```

##### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.parseInt8.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseInt8"}},
        argument = model.Term{literal = model.Literal{string = "-42"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -42:int8}}}}
```

##### max value

**Provisions**: `model.Name{"hydra.core.lib.literals.parseInt8.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseInt8"}},
        argument = model.Term{literal = model.Literal{string = "127"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 127:int8}}}}
```

##### min value

**Provisions**: `model.Name{"hydra.core.lib.literals.parseInt8.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseInt8"}},
        argument = model.Term{literal = model.Literal{string = "-128"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -128:int8}}}}
```

#### noneOnOutOfRangeOrInvalidInput

##### invalid

**Provisions**: `model.Name{"hydra.core.lib.literals.parseInt8.noneOnOutOfRangeOrInvalidInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseInt8"}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### overflow

**Provisions**: `model.Name{"hydra.core.lib.literals.parseInt8.noneOnOutOfRangeOrInvalidInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseInt8"}},
        argument = model.Term{literal = model.Literal{string = "128"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### parseInt16

#### parsesValidLiterals

##### positive

**Provisions**: `model.Name{"hydra.core.lib.literals.parseInt16.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseInt16"}},
        argument = model.Term{literal = model.Literal{string = "1000"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 1000:int16}}}}
```

##### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.parseInt16.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseInt16"}},
        argument = model.Term{literal = model.Literal{string = "-1000"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = -1000:int16}}}}
```

#### noneOnInvalidInput

##### invalid

**Provisions**: `model.Name{"hydra.core.lib.literals.parseInt16.noneOnInvalidInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseInt16"}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### parseInt32

#### parsesValidLiterals

##### positive

**Provisions**: `model.Name{"hydra.core.lib.literals.parseInt32.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseInt32"}},
        argument = model.Term{literal = model.Literal{string = "42"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}}
```

##### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.parseInt32.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseInt32"}},
        argument = model.Term{literal = model.Literal{string = "-42"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -42:int32}}}}
```

#### noneOnInvalidInput

##### invalid

**Provisions**: `model.Name{"hydra.core.lib.literals.parseInt32.noneOnInvalidInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseInt32"}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### parseInt64

#### parsesValidLiterals

##### positive

**Provisions**: `model.Name{"hydra.core.lib.literals.parseInt64.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseInt64"}},
        argument = model.Term{literal = model.Literal{string = "1000000"}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 1000000:int64}}}}
```

##### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.parseInt64.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseInt64"}},
        argument = model.Term{literal = model.Literal{string = "-1000000"}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = -1000000:int64}}}}
```

#### noneOnInvalidInput

##### invalid

**Provisions**: `model.Name{"hydra.core.lib.literals.parseInt64.noneOnInvalidInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseInt64"}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### parseUint8

#### parsesValidLiterals

##### zero

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint8.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint8"}},
        argument = model.Term{literal = model.Literal{string = "0"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 0:uint8}}}}
```

##### typical

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint8.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint8"}},
        argument = model.Term{literal = model.Literal{string = "100"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 100:uint8}}}}
```

##### max value

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint8.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint8"}},
        argument = model.Term{literal = model.Literal{string = "255"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 255:uint8}}}}
```

#### noneOnInvalidOrNegativeInput

##### invalid

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint8.noneOnInvalidOrNegativeInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint8"}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint8.noneOnInvalidOrNegativeInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint8"}},
        argument = model.Term{literal = model.Literal{string = "-1"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### parseUint16

#### parsesValidLiterals

##### zero

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint16.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint16"}},
        argument = model.Term{literal = model.Literal{string = "0"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 0:uint16}}}}
```

##### typical

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint16.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint16"}},
        argument = model.Term{literal = model.Literal{string = "1000"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 1000:uint16}}}}
```

#### noneOnInvalidOrNegativeInput

##### invalid

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint16.noneOnInvalidOrNegativeInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint16"}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint16.noneOnInvalidOrNegativeInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint16"}},
        argument = model.Term{literal = model.Literal{string = "-1"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### parseUint32

#### parsesValidLiterals

##### zero

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint32.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint32"}},
        argument = model.Term{literal = model.Literal{string = "0"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 0:uint32}}}}
```

##### typical

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint32.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint32"}},
        argument = model.Term{literal = model.Literal{string = "100000"}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 100000:uint32}}}}
```

##### max value

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint32.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint32"}},
        argument = model.Term{literal = model.Literal{string = "4294967295"}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            uint32 = 4294967295:uint32}}}}
```

#### noneOnInvalidOrNegativeInput

##### invalid

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint32.noneOnInvalidOrNegativeInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint32"}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint32.noneOnInvalidOrNegativeInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint32"}},
        argument = model.Term{literal = model.Literal{string = "-1"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

#### noneOnOverflow

##### overflow

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint32.noneOnOverflow"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint32"}},
        argument = model.Term{literal = model.Literal{string = "4294967296"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### parseUint64

#### parsesValidLiterals

##### zero

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint64.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint64"}},
        argument = model.Term{literal = model.Literal{string = "0"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 0:uint64}}}}
```

##### typical

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint64.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint64"}},
        argument = model.Term{literal = model.Literal{string = "1000000"}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            uint64 = 1000000:uint64}}}}
```

##### large in-range value

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint64.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint64"}},
        argument = model.Term{
          literal = model.Literal{
            string = "9007199254740991"}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            uint64 = 9007199254740991:uint64}}}}
```

#### noneOnInvalidOrNegativeInput

##### invalid

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint64.noneOnInvalidOrNegativeInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint64"}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint64.noneOnInvalidOrNegativeInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint64"}},
        argument = model.Term{literal = model.Literal{string = "-1"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

#### noneOnOverflow

##### overflow

**Provisions**: `model.Name{"hydra.core.lib.literals.parseUint64.noneOnOverflow"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseUint64"}},
        argument = model.Term{
          literal = model.Literal{
            string = "18446744073709551616"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### parseBigint

#### parsesValidLiterals

##### positive

**Provisions**: `model.Name{"hydra.core.lib.literals.parseBigint.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseBigint"}},
        argument = model.Term{literal = model.Literal{string = "42"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 42:bigint}}}}
```

##### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.parseBigint.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseBigint"}},
        argument = model.Term{literal = model.Literal{string = "-42"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = -42:bigint}}}}
```

##### zero

**Provisions**: `model.Name{"hydra.core.lib.literals.parseBigint.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseBigint"}},
        argument = model.Term{literal = model.Literal{string = "0"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 0:bigint}}}}
```

##### large

**Provisions**: `model.Name{"hydra.core.lib.literals.parseBigint.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseBigint"}},
        argument = model.Term{
          literal = model.Literal{
            string = "123456789012345678901234567890"}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            bigint = 123456789012345678901234567890:bigint}}}}
```

#### noneOnInvalidInput

##### invalid

**Provisions**: `model.Name{"hydra.core.lib.literals.parseBigint.noneOnInvalidInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseBigint"}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### parseFloat32

#### parsesValidLiterals

##### positive

**Provisions**: `model.Name{"hydra.core.lib.literals.parseFloat32.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseFloat32"}},
        argument = model.Term{literal = model.Literal{string = "3.14"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{float = model.FloatValue{float32 = 3.14:float32}}}}
```

##### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.parseFloat32.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseFloat32"}},
        argument = model.Term{literal = model.Literal{string = "-2.5"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{float = model.FloatValue{float32 = -2.5:float32}}}}
```

#### noneOnInvalidInput

##### invalid

**Provisions**: `model.Name{"hydra.core.lib.literals.parseFloat32.noneOnInvalidInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseFloat32"}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### parseFloat64

#### parsesValidLiterals

##### positive

**Provisions**: `model.Name{"hydra.core.lib.literals.parseFloat64.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseFloat64"}},
        argument = model.Term{literal = model.Literal{string = "3.14159"}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.14159:float64}}}}
```

##### negative

**Provisions**: `model.Name{"hydra.core.lib.literals.parseFloat64.parsesValidLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseFloat64"}},
        argument = model.Term{literal = model.Literal{string = "-2.71828"}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{literal = model.Literal{float = model.FloatValue{float64 = -2.71828:float64}}}}
```

#### noneOnInvalidInput

##### invalid

**Provisions**: `model.Name{"hydra.core.lib.literals.parseFloat64.noneOnInvalidInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseFloat64"}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### parseBoolean

#### parsesExactLowercaseLiterals

##### true

**Provisions**: `model.Name{"hydra.core.lib.literals.parseBoolean.parsesExactLowercaseLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseBoolean"}},
        argument = model.Term{literal = model.Literal{string = "true"}}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{boolean = true}}}
```

##### false

**Provisions**: `model.Name{"hydra.core.lib.literals.parseBoolean.parsesExactLowercaseLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseBoolean"}},
        argument = model.Term{literal = model.Literal{string = "false"}}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{boolean = false}}}
```

#### noneOnInvalidInput

##### invalid

**Provisions**: `model.Name{"hydra.core.lib.literals.parseBoolean.noneOnInvalidInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseBoolean"}},
        argument = model.Term{literal = model.Literal{string = "yes"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### parseString

#### parsesQuotedLiterals

##### quoted string

**Provisions**: `model.Name{"hydra.core.lib.literals.parseString.parsesQuotedLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseString"}},
        argument = model.Term{literal = model.Literal{string = "\"hello\""}}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = "hello"}}}
```

##### empty quoted

**Provisions**: `model.Name{"hydra.core.lib.literals.parseString.parsesQuotedLiterals"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseString"}},
        argument = model.Term{literal = model.Literal{string = "\"\""}}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = ""}}}
```

#### noneOnUnquotedInput

##### unquoted

**Provisions**: `model.Name{"hydra.core.lib.literals.parseString.noneOnUnquotedInput"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.parseString"}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### decodesStandardBase64

#### simple base64

**Provisions**: `model.Name{"hydra.core.lib.literals.base64ToBinary.decodesStandardBase64"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.base64ToBinary"}},
        argument = model.Term{literal = model.Literal{string = "aGVsbG8="}}}})
expected: print.model.term model.Term{literal = model.Literal{binary = "aGVsbG8=":binary}}
```

#### empty string

**Provisions**: `model.Name{"hydra.core.lib.literals.base64ToBinary.decodesStandardBase64"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.base64ToBinary"}},
        argument = model.Term{literal = model.Literal{string = ""}}}})
expected: print.model.term model.Term{literal = model.Literal{binary = "":binary}}
```

### encodesStandardBase64

#### simple binary

**Provisions**: `model.Name{"hydra.core.lib.literals.binaryToBase64.encodesStandardBase64"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.binaryToBase64"}},
        argument = model.Term{
          literal = model.Literal{
            binary = "aGVsbG8=":binary}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "aGVsbG8="}}
```

#### empty binary

**Provisions**: `model.Name{"hydra.core.lib.literals.binaryToBase64.encodesStandardBase64"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.binaryToBase64"}},
        argument = model.Term{literal = model.Literal{binary = "":binary}}}})
expected: print.model.term model.Term{literal = model.Literal{string = ""}}
```

### returnsUnsignedByteValues

#### empty binary

**Provisions**: `model.Name{"hydra.core.lib.literals.binaryToBytes.returnsUnsignedByteValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.binaryToBytes"}},
        argument = model.Term{literal = model.Literal{binary = "":binary}}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

#### simple binary

**Provisions**: `model.Name{"hydra.core.lib.literals.binaryToBytes.returnsUnsignedByteValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.binaryToBytes"}},
        argument = model.Term{literal = model.Literal{binary = "YWI=":binary}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 97:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 98:int32}}}]}
```

#### byte value above 127 stays unsigned

**Provisions**: `model.Name{"hydra.core.lib.literals.binaryToBytes.returnsUnsignedByteValues"}`

```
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
          variable = model.Name{"hydra.core.lib.literals.binaryToBytes"}},
        argument = model.Term{literal = model.Literal{binary = "/wCA":binary}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 255:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 128:int32}}}]}
```
