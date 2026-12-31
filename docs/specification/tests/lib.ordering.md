<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.ordering

Generated from the kernel test module `hydra.core.test.lib.ordering` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/ordering.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.errors as errors
import hydra.core.lib.eithers as eithers
import hydra.core.lib.maps as maps
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.reduction as reduction
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
import hydra.core.typing as typing
```

## hydra.core.lib.ordering primitives

### compare

#### threeWayClassification

##### less than (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### equal (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"equalTo"}, term = model.Term{`unit`}}}}
```

##### greater than (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}}
```

#### threeWayClassification

##### less than (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.5:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.5:float64}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### equal (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 3.14:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.14:float64}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"equalTo"}, term = model.Term{`unit`}}}}
```

##### greater than (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 5.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.0:float64}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}}
```

##### negative vs positive

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = -1.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.0:float64}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

#### ieee754 total order

##### negative zero before positive zero

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = -0.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### positive zero after negative zero

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 0.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -0.0:float64}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}}
```

##### negative zero equal to itself

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = -0.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -0.0:float64}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"equalTo"}, term = model.Term{`unit`}}}}
```

##### infinity before NaN

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = Infinity:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = NaN:float64}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### NaN after infinity

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = NaN:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = Infinity:float64}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}}
```

##### NaN equal to itself

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = NaN:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = NaN:float64}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"equalTo"}, term = model.Term{`unit`}}}}
```

##### negative infinity before negative finite

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = -Infinity:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -1.0:float64}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### negative finite before negative zero

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = -1.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = -0.0:float64}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### positive finite before infinity

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = Infinity:float64}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### sorting a list with every special value yields the total order

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.sort"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}},
            model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0:float64}}},
            model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.0:float64}}},
            model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}},
            model.Term{literal = model.Literal{float = model.FloatValue{float64 = -Infinity:float64}}},
            model.Term{literal = model.Literal{float = model.FloatValue{float64 = Infinity:float64}}},
            model.Term{literal = model.Literal{float = model.FloatValue{float64 = -1.0:float64}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{float = model.FloatValue{float64 = -Infinity:float64}}},
      model.Term{literal = model.Literal{float = model.FloatValue{float64 = -1.0:float64}}},
      model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.0:float64}}},
      model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}},
      model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0:float64}}},
      model.Term{literal = model.Literal{float = model.FloatValue{float64 = Infinity:float64}}},
      model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}]}
```

#### binary bytewise order

##### proper prefix is less

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                binary = "AQ==":binary}}}},
        argument = model.Term{literal = model.Literal{binary = "AQE=":binary}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### longer is greater than its prefix

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                binary = "AQE=":binary}}}},
        argument = model.Term{literal = model.Literal{binary = "AQ==":binary}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}}
```

##### larger first byte is greater

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                binary = "AQ==":binary}}}},
        argument = model.Term{literal = model.Literal{binary = "AA==":binary}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}}
```

##### high byte is greater than low byte (unsigned)

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                binary = "/w==":binary}}}},
        argument = model.Term{literal = model.Literal{binary = "AQ==":binary}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}}
```

##### equal

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                binary = "AQI=":binary}}}},
        argument = model.Term{literal = model.Literal{binary = "AQI=":binary}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"equalTo"}, term = model.Term{`unit`}}}}
```

##### empty is less than non-empty

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                binary = "":binary}}}},
        argument = model.Term{literal = model.Literal{binary = "AA==":binary}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

#### decimalScaleTiebreak

##### different value

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.decimalScaleTiebreak"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.1}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.2}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### same value, same scale

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.decimalScaleTiebreak"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.1}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.1}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"equalTo"}, term = model.Term{`unit`}}}}
```

##### same value, scale tiebreak

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.decimalScaleTiebreak"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.1}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.10}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### same value, scale tiebreak (larger scale)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.decimalScaleTiebreak"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.10}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.100}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### same value, scale tiebreak (transitively)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.decimalScaleTiebreak"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.1}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.100}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

#### threeWayClassification

##### less than (lexicographic)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                string = "apple"}}}},
        argument = model.Term{literal = model.Literal{string = "banana"}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### equal (string)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                string = "hello"}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"equalTo"}, term = model.Term{`unit`}}}}
```

##### greater than (lexicographic)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                string = "zebra"}}}},
        argument = model.Term{literal = model.Literal{string = "apple"}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}}
```

##### empty vs non-empty

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                string = ""}}}},
        argument = model.Term{literal = model.Literal{string = "a"}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### prefix vs longer

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                string = "ab"}}}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### astral character greater than BMP private-use character

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                string = "🌍"}}}},
        argument = model.Term{literal = model.Literal{string = ""}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}}
```

#### threeWayClassification

##### less than (elementwise)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### less than (shorter prefix)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### equal (list)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"equalTo"}, term = model.Term{`unit`}}}}
```

##### greater than (list)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}}
```

#### threeWayClassification

##### equal, same construction order

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              set = set{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}},
        argument = model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"equalTo"}, term = model.Term{`unit`}}}}
```

##### equal, different construction order

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              set = set{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}},
        argument = model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"equalTo"}, term = model.Term{`unit`}}}}
```

##### less than (canonical order)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              set = set{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}}}},
        argument = model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### greater than (canonical order)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              set = set{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}},
        argument = model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}}
```

##### empty set is less than a non-empty set

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              set = set{}⟨model.Term⟩}}},
        argument = model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### a set whose canonical sequence extends another's is greater

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              set = set{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}},
        argument = model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}}
```

##### comparison is by canonical sequence, not size

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              set = set{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}},
        argument = model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}}
```

#### threeWayClassification

##### equal, same insertion order

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"equalTo"}, term = model.Term{`unit`}}}}
```

##### equal, different insertion order

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"equalTo"}, term = model.Term{`unit`}}}}
```

##### less than (by key)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### less than (by value, same key)

**Provisions**: `model.Name{"hydra.core.lib.ordering.compare.threeWayClassification"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

### gt

#### strictGreaterThan

##### greater (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gt.strictGreaterThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gt.strictGreaterThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### less (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gt.strictGreaterThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### strictGreaterThan

##### greater (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gt.strictGreaterThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gt"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 5.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gt.strictGreaterThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gt"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 3.14:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.14:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### less (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gt.strictGreaterThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gt"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.5:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### strictGreaterThan

##### greater (lexicographic)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gt.strictGreaterThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gt"}},
            argument = model.Term{
              literal = model.Literal{
                string = "zebra"}}}},
        argument = model.Term{literal = model.Literal{string = "apple"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal (string)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gt.strictGreaterThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gt"}},
            argument = model.Term{
              literal = model.Literal{
                string = "hello"}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### less (string)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gt.strictGreaterThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gt"}},
            argument = model.Term{
              literal = model.Literal{
                string = "apple"}}}},
        argument = model.Term{literal = model.Literal{string = "banana"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### astral after BMP (code point)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gt.strictGreaterThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gt"}},
            argument = model.Term{
              literal = model.Literal{
                string = "😀"}}}},
        argument = model.Term{literal = model.Literal{string = "～"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

### gte

#### greaterThanOrEqual

##### greater (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gte.greaterThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gte"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gte.greaterThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gte"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### less (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gte.greaterThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gte"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### greaterThanOrEqual

##### greater (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gte.greaterThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gte"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 5.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gte.greaterThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gte"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 3.14:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.14:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### less (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gte.greaterThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gte"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.5:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### greaterThanOrEqual

##### greater (lexicographic)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gte.greaterThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gte"}},
            argument = model.Term{
              literal = model.Literal{
                string = "zebra"}}}},
        argument = model.Term{literal = model.Literal{string = "apple"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal (string)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gte.greaterThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gte"}},
            argument = model.Term{
              literal = model.Literal{
                string = "hello"}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### less (string)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gte.greaterThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gte"}},
            argument = model.Term{
              literal = model.Literal{
                string = "apple"}}}},
        argument = model.Term{literal = model.Literal{string = "banana"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### greaterThanOrEqual

##### greater (decimal)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gte.greaterThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gte"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.2}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.1}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal, same scale

**Provisions**: `model.Name{"hydra.core.lib.ordering.gte.greaterThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gte"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.1}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.1}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal value, scale tiebreak (smaller scale wins)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gte.greaterThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gte"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.10}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.1}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### less (decimal)

**Provisions**: `model.Name{"hydra.core.lib.ordering.gte.greaterThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.gte"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.1}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.2}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

### lt

#### strictLessThan

##### less (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lt.strictLessThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lt.strictLessThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### greater (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lt.strictLessThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### strictLessThan

##### less (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lt.strictLessThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lt"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.5:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lt.strictLessThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lt"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 3.14:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.14:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### greater (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lt.strictLessThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lt"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 5.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### strictLessThan

##### less (lexicographic)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lt.strictLessThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lt"}},
            argument = model.Term{
              literal = model.Literal{
                string = "apple"}}}},
        argument = model.Term{literal = model.Literal{string = "banana"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal (string)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lt.strictLessThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lt"}},
            argument = model.Term{
              literal = model.Literal{
                string = "hello"}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### greater (string)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lt.strictLessThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lt"}},
            argument = model.Term{
              literal = model.Literal{
                string = "zebra"}}}},
        argument = model.Term{literal = model.Literal{string = "apple"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### BMP before astral (code point)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lt.strictLessThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lt"}},
            argument = model.Term{
              literal = model.Literal{
                string = "～"}}}},
        argument = model.Term{literal = model.Literal{string = "😀"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### U+E000 before U+10000 (code point)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lt.strictLessThan"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lt"}},
            argument = model.Term{
              literal = model.Literal{
                string = ""}}}},
        argument = model.Term{literal = model.Literal{string = "𐀀"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

### lte

#### lessThanOrEqual

##### less (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lte.lessThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lte"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lte.lessThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lte"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### greater (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lte.lessThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lte"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### lessThanOrEqual

##### less (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lte.lessThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lte"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.5:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lte.lessThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lte"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 3.14:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.14:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### greater (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lte.lessThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lte"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 5.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### lessThanOrEqual

##### less (lexicographic)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lte.lessThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lte"}},
            argument = model.Term{
              literal = model.Literal{
                string = "apple"}}}},
        argument = model.Term{literal = model.Literal{string = "banana"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal (string)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lte.lessThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lte"}},
            argument = model.Term{
              literal = model.Literal{
                string = "hello"}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### greater (string)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lte.lessThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lte"}},
            argument = model.Term{
              literal = model.Literal{
                string = "zebra"}}}},
        argument = model.Term{literal = model.Literal{string = "apple"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### lessThanOrEqual

##### less (decimal)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lte.lessThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lte"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.1}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.2}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal, same scale

**Provisions**: `model.Name{"hydra.core.lib.ordering.lte.lessThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lte"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.1}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.1}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### equal value, scale tiebreak (smaller scale wins)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lte.lessThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lte"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.1}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.10}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### greater (decimal)

**Provisions**: `model.Name{"hydra.core.lib.ordering.lte.lessThanOrEqual"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.lte"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.2}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.1}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

### max

#### returnsLargerOperand

##### first greater (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.max.returnsLargerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.max"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}
```

##### second greater (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.max.returnsLargerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.max"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}
```

##### equal (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.max.returnsLargerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.max"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}
```

#### returnsLargerOperand

##### first greater (string)

**Provisions**: `model.Name{"hydra.core.lib.ordering.max.returnsLargerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.max"}},
            argument = model.Term{
              literal = model.Literal{
                string = "zebra"}}}},
        argument = model.Term{literal = model.Literal{string = "apple"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "zebra"}}
```

##### second greater (string)

**Provisions**: `model.Name{"hydra.core.lib.ordering.max.returnsLargerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.max"}},
            argument = model.Term{
              literal = model.Literal{
                string = "apple"}}}},
        argument = model.Term{literal = model.Literal{string = "zebra"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "zebra"}}
```

##### equal (string)

**Provisions**: `model.Name{"hydra.core.lib.ordering.max.returnsLargerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.max"}},
            argument = model.Term{
              literal = model.Literal{
                string = "hello"}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "hello"}}
```

##### astral larger than BMP (code point)

**Provisions**: `model.Name{"hydra.core.lib.ordering.max.returnsLargerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.max"}},
            argument = model.Term{
              literal = model.Literal{
                string = "～"}}}},
        argument = model.Term{literal = model.Literal{string = "😀"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "😀"}}
```

#### returnsLargerOperand

##### first greater (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.max.returnsLargerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.max"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 5.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 5.0:float64}}}
```

##### second greater (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.max.returnsLargerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.max"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 3.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 5.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 5.0:float64}}}
```

##### equal (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.max.returnsLargerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.max"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 3.14:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.14:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.14:float64}}}
```

#### returnsLargerOperand

##### first greater (decimal)

**Provisions**: `model.Name{"hydra.core.lib.ordering.max.returnsLargerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.max"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.2}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.1}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 1.2}}
```

##### second greater (decimal)

**Provisions**: `model.Name{"hydra.core.lib.ordering.max.returnsLargerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.max"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.1}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.2}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 1.2}}
```

### min

#### returnsSmallerOperand

##### first less (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.min.returnsSmallerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.min"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}
```

##### second less (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.min.returnsSmallerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.min"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}
```

##### equal (int32)

**Provisions**: `model.Name{"hydra.core.lib.ordering.min.returnsSmallerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.min"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}
```

#### returnsSmallerOperand

##### first less (string)

**Provisions**: `model.Name{"hydra.core.lib.ordering.min.returnsSmallerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.min"}},
            argument = model.Term{
              literal = model.Literal{
                string = "apple"}}}},
        argument = model.Term{literal = model.Literal{string = "zebra"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "apple"}}
```

##### second less (string)

**Provisions**: `model.Name{"hydra.core.lib.ordering.min.returnsSmallerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.min"}},
            argument = model.Term{
              literal = model.Literal{
                string = "zebra"}}}},
        argument = model.Term{literal = model.Literal{string = "apple"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "apple"}}
```

##### equal (string)

**Provisions**: `model.Name{"hydra.core.lib.ordering.min.returnsSmallerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.min"}},
            argument = model.Term{
              literal = model.Literal{
                string = "hello"}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "hello"}}
```

#### returnsSmallerOperand

##### first less (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.min.returnsSmallerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.min"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.5:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.5:float64}}}
```

##### second less (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.min.returnsSmallerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.min"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 2.5:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.5:float64}}}
```

##### equal (float64)

**Provisions**: `model.Name{"hydra.core.lib.ordering.min.returnsSmallerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.min"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 3.14:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.14:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.14:float64}}}
```

#### returnsSmallerOperand

##### first less (decimal)

**Provisions**: `model.Name{"hydra.core.lib.ordering.min.returnsSmallerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.min"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.1}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.2}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 1.1}}
```

##### second less (decimal)

**Provisions**: `model.Name{"hydra.core.lib.ordering.min.returnsSmallerOperand"}`

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.min"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.2}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.1}}}})
expected: print.model.term model.Term{literal = model.Literal{decimal = 1.1}}
```

### object-level values

#### declared variant order

##### compare: an earlier variant is less

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"Number"},
                field = model.Field{
                  name = model.Name{"int"},
                  term = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 1:int32}}}}}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"Number"},
            field = model.Field{
              name = model.Name{"float"},
              term = model.Term{
                literal = model.Literal{
                  float = model.FloatValue{
                    float32 = 100.0:float32}}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}}
```

##### compare: a later variant is greater

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"Number"},
                field = model.Field{
                  name = model.Name{"float"},
                  term = model.Term{
                    literal = model.Literal{
                      float = model.FloatValue{
                        float32 = 100.0:float32}}}}}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"Number"},
            field = model.Field{
              name = model.Name{"int"},
              term = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 1:int32}}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}}
```

##### compare: the same variant compares by payload

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"Number"},
                field = model.Field{
                  name = model.Name{"int"},
                  term = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 2:int32}}}}}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"Number"},
            field = model.Field{
              name = model.Name{"int"},
              term = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 1:int32}}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}}
```

##### max picks the later variant

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.max"}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"Number"},
                field = model.Field{
                  name = model.Name{"float"},
                  term = model.Term{
                    literal = model.Literal{
                      float = model.FloatValue{
                        float32 = 100.0:float32}}}}}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"Number"},
            field = model.Field{
              name = model.Name{"int"},
              term = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 1:int32}}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"Number"},
      field = model.Field{
        name = model.Name{"float"},
        term = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float32 = 100.0:float32}}}}}}
```

##### lists.sort sorts by declared order

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.sort"}},
        argument = model.Term{
          list = [
            model.Term{
              inject = model.Injection{
                typeName = model.Name{"Number"},
                field = model.Field{
                  name = model.Name{"float"},
                  term = model.Term{
                    literal = model.Literal{
                      float = model.FloatValue{
                        float32 = 100.0:float32}}}}}},
            model.Term{
              inject = model.Injection{
                typeName = model.Name{"Number"},
                field = model.Field{
                  name = model.Name{"int"},
                  term = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 1:int32}}}}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"Number"},
          field = model.Field{
            name = model.Name{"int"},
            term = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}}},
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"Number"},
          field = model.Field{
            name = model.Name{"float"},
            term = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float32 = 100.0:float32}}}}}}]}
```

##### sets.toList lists elements in declared order

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.sets.toList"}},
        argument = model.Term{
          set = set{
            model.Term{
              inject = model.Injection{
                typeName = model.Name{"Number"},
                field = model.Field{
                  name = model.Name{"float"},
                  term = model.Term{
                    literal = model.Literal{
                      float = model.FloatValue{
                        float32 = 100.0:float32}}}}}},
            model.Term{
              inject = model.Injection{
                typeName = model.Name{"Number"},
                field = model.Field{
                  name = model.Name{"int"},
                  term = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 1:int32}}}}}}}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"Number"},
          field = model.Field{
            name = model.Name{"int"},
            term = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}}},
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"Number"},
          field = model.Field{
            name = model.Name{"float"},
            term = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float32 = 100.0:float32}}}}}}]}
```

##### maps.keys lists keys in declared order

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.maps.keys"}},
        argument = model.Term{
          map = map{
            model.Term{
              inject = model.Injection{
                typeName = model.Name{"Number"},
                field = model.Field{
                  name = model.Name{"float"},
                  term = model.Term{
                    literal = model.Literal{
                      float = model.FloatValue{
                        float32 = 100.0:float32}}}}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
            model.Term{
              inject = model.Injection{
                typeName = model.Name{"Number"},
                field = model.Field{
                  name = model.Name{"int"},
                  term = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 1:int32}}}}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"Number"},
          field = model.Field{
            name = model.Name{"int"},
            term = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}}},
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"Number"},
          field = model.Field{
            name = model.Name{"float"},
            term = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float32 = 100.0:float32}}}}}}]}
```

#### annotations are ignored

##### equal ignores a nested annotation

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              list = [
                model.Term{
                  annotated = model.AnnotatedTerm{
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}},
                    annotation = model.Term{
                      map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                          (λn:model.Name. model.Term{variable = n})
                          map{
                            model.Name{"note"} = model.Term{literal = model.Literal{string = "hello"}}}}}}]}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### compare ignores a nested annotation

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              list = [
                model.Term{
                  annotated = model.AnnotatedTerm{
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}},
                    annotation = model.Term{
                      map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                          (λn:model.Name. model.Term{variable = n})
                          map{
                            model.Name{"note"} = model.Term{literal = model.Literal{string = "hello"}}}}}}]}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.util.Comparison"},
      field = model.Field{name = model.Name{"equalTo"}, term = model.Term{`unit`}}}}
```

##### a map key with a nested annotation is the same key

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.maps.size"}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.maps.insert"}},
                    argument = model.Term{
                      list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 2:int32}}}}},
            argument = model.Term{
              map = map{
                model.Term{
                  list = [
                    model.Term{
                      annotated = model.AnnotatedTerm{
                        body = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 1:int32}}},
                        annotation = model.Term{
                          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                              (λn:model.Name. model.Term{variable = n})
                              map{
                                model.Name{"note"} = model.Term{literal = model.Literal{string = "hello"}}}}}}]} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}
```

##### map keys are stored without annotations

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.maps.keys"}},
        argument = model.Term{
          map = map{
            model.Term{
              list = [
                model.Term{
                  annotated = model.AnnotatedTerm{
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}},
                    annotation = model.Term{
                      map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                          (λn:model.Name. model.Term{variable = n})
                          map{
                            model.Name{"note"} = model.Term{literal = model.Literal{string = "hello"}}}}}}]} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}}}})
expected: print.model.term
  model.Term{
    list = [model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]}
```

##### set elements are stored without annotations

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.sets.toList"}},
        argument = model.Term{
          set = set{
            model.Term{
              list = [
                model.Term{
                  annotated = model.AnnotatedTerm{
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}},
                    annotation = model.Term{
                      map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                          (λn:model.Name. model.Term{variable = n})
                          map{
                            model.Name{"note"} = model.Term{literal = model.Literal{string = "hello"}}}}}}]}}}}})
expected: print.model.term
  model.Term{
    list = [model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}]}
```
