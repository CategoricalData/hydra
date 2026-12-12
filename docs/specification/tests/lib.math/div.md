<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.math / div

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

### div

#### flooredQuotientWhenDivisorNonzero

##### i8 pp

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int8 = 7:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 2:int8}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 3:int8}}}}
```

##### i8 np

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int8 = -7:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 2:int8}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -4:int8}}}}
```

##### i8 pn

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int8 = 7:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = -2:int8}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -4:int8}}}}
```

##### i8 nn

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int8 = -7:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = -2:int8}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 3:int8}}}}
```

##### i8 np-exact

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int8 = -6:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 2:int8}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -3:int8}}}}
```

##### i16 pp

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int16 = 7:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 2:int16}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 3:int16}}}}
```

##### i16 np

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int16 = -7:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 2:int16}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = -4:int16}}}}
```

##### i16 pn

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int16 = 7:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = -2:int16}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = -4:int16}}}}
```

##### i16 nn

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int16 = -7:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = -2:int16}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 3:int16}}}}
```

##### i16 np-exact

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int16 = -6:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 2:int16}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = -3:int16}}}}
```

##### i32 pp

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 7:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 2:int32}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}
```

##### i32 np

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = -7:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 2:int32}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -4:int32}}}}
```

##### i32 pn

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 7:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = -2:int32}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -4:int32}}}}
```

##### i32 nn

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = -7:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = -2:int32}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}
```

##### i32 np-exact

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = -6:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 2:int32}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -3:int32}}}}
```

##### i32 pn-exact

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 6:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = -2:int32}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -3:int32}}}}
```

##### i64 pp

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int64 = 7:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 2:int64}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 3:int64}}}}
```

##### i64 np

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int64 = -7:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 2:int64}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = -4:int64}}}}
```

##### i64 pn

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int64 = 7:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = -2:int64}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = -4:int64}}}}
```

##### i64 nn

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int64 = -7:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = -2:int64}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 3:int64}}}}
```

##### i64 np-exact

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int64 = -6:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 2:int64}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = -3:int64}}}}
```

##### u8 nominal

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  uint8 = 7:uint8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 2:uint8}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 3:uint8}}}}
```

##### u8 max

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  uint8 = 255:uint8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 1:uint8}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 255:uint8}}}}
```

##### u16 nominal

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  uint16 = 7:uint16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 2:uint16}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 3:uint16}}}}
```

##### u16 max

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  uint16 = 65535:uint16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 1:uint16}}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 65535:uint16}}}}
```

##### u32 nominal

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  uint32 = 7:uint32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 2:uint32}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 3:uint32}}}}
```

##### u32 max

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  uint32 = 4294967295:uint32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 1:uint32}}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            uint32 = 4294967295:uint32}}}}
```

##### u64 nominal

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  uint64 = 7:uint64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 2:uint64}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 3:uint64}}}}
```

##### u64 max

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  uint64 = 18446744073709551615:uint64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 1:uint64}}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            uint64 = 18446744073709551615:uint64}}}}
```

##### big pp

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  bigint = 7:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 2:bigint}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 3:bigint}}}}
```

##### big np

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  bigint = -7:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 2:bigint}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = -4:bigint}}}}
```

##### big nn

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  bigint = -7:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = -2:bigint}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 3:bigint}}}}
```

##### big large

**Provisions**: `model.Name{"hydra.core.lib.math.div.flooredQuotientWhenDivisorNonzero"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  bigint = 1267650600228229401496703205376:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 1125899906842624:bigint}}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            bigint = 1125899906842624:bigint}}}}
```

#### noneOnZeroDivisorWraparoundAtMinBound

##### i8 zero

**Provisions**: `model.Name{"hydra.core.lib.math.div.noneOnZeroDivisorWraparoundAtMinBound"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int8 = 7:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = 0:int8}}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### i8 min-neg1

**Provisions**: `model.Name{"hydra.core.lib.math.div.noneOnZeroDivisorWraparoundAtMinBound"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int8 = -128:int8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int8 = -1:int8}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -128:int8}}}}
```

##### i16 zero

**Provisions**: `model.Name{"hydra.core.lib.math.div.noneOnZeroDivisorWraparoundAtMinBound"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int16 = 7:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = 0:int16}}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### i16 min-neg1

**Provisions**: `model.Name{"hydra.core.lib.math.div.noneOnZeroDivisorWraparoundAtMinBound"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int16 = -32768:int16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int16 = -1:int16}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = -32768:int16}}}}
```

##### i32 zero

**Provisions**: `model.Name{"hydra.core.lib.math.div.noneOnZeroDivisorWraparoundAtMinBound"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 7:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 0:int32}}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### i32 min-neg1

**Provisions**: `model.Name{"hydra.core.lib.math.div.noneOnZeroDivisorWraparoundAtMinBound"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = -2147483648:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = -1:int32}}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            int32 = -2147483648:int32}}}}
```

##### i64 zero

**Provisions**: `model.Name{"hydra.core.lib.math.div.noneOnZeroDivisorWraparoundAtMinBound"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int64 = 7:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = 0:int64}}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### i64 min-neg1

**Provisions**: `model.Name{"hydra.core.lib.math.div.noneOnZeroDivisorWraparoundAtMinBound"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int64 = -9223372036854775808:int64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int64 = -1:int64}}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            int64 = -9223372036854775808:int64}}}}
```

##### u8 zero

**Provisions**: `model.Name{"hydra.core.lib.math.div.noneOnZeroDivisorWraparoundAtMinBound"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  uint8 = 7:uint8}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint8 = 0:uint8}}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### u16 zero

**Provisions**: `model.Name{"hydra.core.lib.math.div.noneOnZeroDivisorWraparoundAtMinBound"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  uint16 = 7:uint16}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint16 = 0:uint16}}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### u32 zero

**Provisions**: `model.Name{"hydra.core.lib.math.div.noneOnZeroDivisorWraparoundAtMinBound"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  uint32 = 7:uint32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint32 = 0:uint32}}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### u64 zero

**Provisions**: `model.Name{"hydra.core.lib.math.div.noneOnZeroDivisorWraparoundAtMinBound"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  uint64 = 7:uint64}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              uint64 = 0:uint64}}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### big zero

**Provisions**: `model.Name{"hydra.core.lib.math.div.noneOnZeroDivisorWraparoundAtMinBound"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  bigint = 7:bigint}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              bigint = 0:bigint}}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```
