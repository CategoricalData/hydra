<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.differentiation

Generated from the kernel test module `hydra.core.test.differentiation` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/differentiation.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.differentiation as differentiation
import hydra.core.lib.eithers as eithers
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.reduction as reduction
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
import hydra.core.variables as variables
```

## differentiation

### basic rules

#### variable wrt itself

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm model.Name{"x"} model.Term{variable = model.Name{"x"}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0:float64}}}
```

#### variable wrt different variable

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm model.Name{"x"} model.Term{variable = model.Name{"y"}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

#### float64 literal

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{literal = model.Literal{float = model.FloatValue{float64 = 42.0:float64}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

#### zero literal

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

#### identity function

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateFunction
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        literal = model.Literal{
          float = model.FloatValue{
            float64 = 1.0:float64}}}}}
```

#### constant function

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateFunction
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 5.0:float64}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        literal = model.Literal{
          float = model.FloatValue{
            float64 = 0.0:float64}}}}}
```

#### function derivative of a non-function

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateFunction
    model.Term{literal = model.Literal{float = model.FloatValue{float64 = 5.0:float64}}})
expected: "error"
```

#### lambda binding different variable

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"y"},
        domain = none⟨model.Type⟩,
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"y"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        literal = model.Literal{
          float = model.FloatValue{
            float64 = 1.0:float64}}}}}
```

#### lambda shadowing differentiation variable

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        literal = model.Literal{
          float = model.FloatValue{
            float64 = 0.0:float64}}}}}
```

### unary primitives

#### sin of variable

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.sin"}},
        argument = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.math.mulFloat64"}},
          argument = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.math.cos"}},
              argument = model.Term{
                variable = model.Name{"x"}}}}}},
      argument = model.Term{
        literal = model.Literal{
          float = model.FloatValue{
            float64 = 1.0:float64}}}}}
```

#### exp of variable

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.exp"}},
        argument = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.math.mulFloat64"}},
          argument = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.math.exp"}},
              argument = model.Term{
                variable = model.Name{"x"}}}}}},
      argument = model.Term{
        literal = model.Literal{
          float = model.FloatValue{
            float64 = 1.0:float64}}}}}
```

#### sin of different variable

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.sin"}},
        argument = model.Term{variable = model.Name{"y"}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.math.mulFloat64"}},
          argument = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.math.cos"}},
              argument = model.Term{
                variable = model.Name{"y"}}}}}},
      argument = model.Term{
        literal = model.Literal{
          float = model.FloatValue{
            float64 = 0.0:float64}}}}}
```

### binary primitives

#### add variable to itself

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.add"}},
            argument = model.Term{
              variable = model.Name{"x"}}}},
        argument = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.math.addFloat64"}},
          argument = model.Term{
            literal = model.Literal{
              float = model.FloatValue{
                float64 = 1.0:float64}}}}},
      argument = model.Term{
        literal = model.Literal{
          float = model.FloatValue{
            float64 = 1.0:float64}}}}}
```

#### multiply variable by itself

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.mul"}},
            argument = model.Term{
              variable = model.Name{"x"}}}},
        argument = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.math.addFloat64"}},
          argument = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.math.mulFloat64"}},
                  argument = model.Term{
                    variable = model.Name{"x"}}}},
              argument = model.Term{
                literal = model.Literal{
                  float = model.FloatValue{
                    float64 = 1.0:float64}}}}}}},
      argument = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.math.mulFloat64"}},
              argument = model.Term{
                variable = model.Name{"x"}}}},
          argument = model.Term{
            literal = model.Literal{
              float = model.FloatValue{
                float64 = 1.0:float64}}}}}}}
```

#### subtract constant from variable

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.sub"}},
            argument = model.Term{
              variable = model.Name{"x"}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 5.0:float64}}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.math.subFloat64"}},
          argument = model.Term{
            literal = model.Literal{
              float = model.FloatValue{
                float64 = 1.0:float64}}}}},
      argument = model.Term{
        literal = model.Literal{
          float = model.FloatValue{
            float64 = 0.0:float64}}}}}
```

### chain rule

#### application of an unknown variable

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"g"}},
        argument = model.Term{variable = model.Name{"x"}}}})
expected: "error"
```

#### application of an unknown binary primitive

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"g"}},
            argument = model.Term{
              variable = model.Name{"x"}}}},
        argument = model.Term{variable = model.Name{"x"}}}})
expected: "error"
```

#### application of an unknown curried head

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"y"}}}},
            argument = model.Term{
              variable = model.Name{"x"}}}},
        argument = model.Term{variable = model.Name{"x"}}}})
expected: "error"
```

#### error inside a list element

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      list = [
        model.Term{variable = model.Name{"x"}},
        model.Term{
          application = model.Application{
            function = model.Term{variable = model.Name{"g"}},
            argument = model.Term{variable = model.Name{"x"}}}}]})
expected: "error"
```

#### application of a lambda

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      application = model.Application{
        function = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              variable = model.Name{"y"}}}},
        argument = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.math.mulFloat64"}},
          argument = model.Term{
            application = model.Application{
              function = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"y"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    literal = model.Literal{
                      float = model.FloatValue{
                        float64 = 1.0:float64}}}}},
              argument = model.Term{
                variable = model.Name{"x"}}}}}},
      argument = model.Term{
        literal = model.Literal{
          float = model.FloatValue{
            float64 = 1.0:float64}}}}}
```

#### nested sin(cos(x))

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.sin"}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.cos"}},
            argument = model.Term{
              variable = model.Name{"x"}}}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.math.mulFloat64"}},
          argument = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.math.cos"}},
              argument = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.math.cos"}},
                  argument = model.Term{
                    variable = model.Name{"x"}}}}}}}},
      argument = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.math.mulFloat64"}},
              argument = model.Term{
                application = model.Application{
                  function = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"_x"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"hydra.core.lib.math.negateFloat64"}},
                          argument = model.Term{
                            application = model.Application{
                              function = model.Term{
                                variable = model.Name{"hydra.core.lib.math.sin"}},
                              argument = model.Term{
                                variable = model.Name{"_x"}}}}}}}},
                  argument = model.Term{
                    variable = model.Name{"x"}}}}}},
          argument = model.Term{
            literal = model.Literal{
              float = model.FloatValue{
                float64 = 1.0:float64}}}}}}}
```

### structural

#### list of terms

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      list = [
        model.Term{variable = model.Name{"x"}},
        model.Term{literal = model.Literal{float = model.FloatValue{float64 = 5.0:float64}}}]})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0:float64}}},
      model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}]}
```

#### pair of terms

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm
    model.Name{"x"}
    model.Term{
      pair = (
          model.Term{variable = model.Name{"x"}},
          model.Term{literal = model.Literal{float = model.FloatValue{float64 = 5.0:float64}}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.term
  model.Term{
    pair = (
        model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0:float64}}},
        model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}})⟨model.Term⟩⟨model.Term⟩}
```

#### unit term

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.differentiateTerm model.Name{"x"} model.Term{`unit`})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

### evaluate derivatives

#### d/dx(x) at 3.0

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 3.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{variable = model.Name{"x"}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0:float64}}}
```

#### d/dx(42.0) at 3.0

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 3.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  literal = model.Literal{
                    float = model.FloatValue{
                      float64 = 42.0:float64}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

#### d/dx(x+x) at 3.0

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 3.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.add"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 2.0:float64}}}
```

#### d/dx(x*x) at 3.0

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 3.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.mul"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 6.0:float64}}}
```

#### d/dx(x*x) at 5.0

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 5.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.mul"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 10.0:float64}}}
```

#### d/dx(x-5) at 7.0

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 7.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.sub"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        float = model.FloatValue{
                          float64 = 5.0:float64}}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0:float64}}}
```

#### d/dx(sin(x)) at 0.0

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 0.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.sin"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0:float64}}}
```

#### d/dx(sin(x)) at pi/2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.5707963267948966:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.sin"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 6.12323399574e-17:float64}}}
```

#### d/dx(cos(x)) at 1.0

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.cos"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.841470984808:float64}}}
```

#### d/dx(cos(x)) at pi

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 3.141592653589793:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.cos"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -1.22464679915e-16:float64}}}
```

#### d/dx(exp(x)) at 0.0

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 0.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.exp"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0:float64}}}
```

#### d/dx(exp(x)) at 1.0

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.exp"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 2.71828182846:float64}}}
```

#### d/dx(log(x)) at 1.0

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.log"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0:float64}}}
```

#### d/dx(log(x)) at e

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 2.718281828459045:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.log"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.367879441171:float64}}}
```

#### d/dx(sqrt(x)) at 4.0

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 4.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.sqrt"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.25:float64}}}
```

#### d/dx(x^3) at 2.0

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 2.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.pow"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        float = model.FloatValue{
                          float64 = 3.0:float64}}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 12.0:float64}}}
```

#### d/dx(sin(cos(x))) at 0.5

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 0.5:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.sin"}},
                    argument = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.cos"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.30635890919:float64}}}
```

#### d/dx(sin(cos(x))) at 1.0

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.sin"}},
                    argument = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.cos"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.721606149063:float64}}}
```

#### d/dx(exp(sin(x))) at 0.0

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 0.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.exp"}},
                    argument = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.sin"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0:float64}}}
```

#### d/dx(x*sin(x)) at pi

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 3.141592653589793:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.mul"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.sin"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -3.14159265359:float64}}}
```

### gradient check

#### x^2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int32 = 5:int32}}}}},
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 2.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.mul"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 4.0:float64}}}
```

#### sin(x)

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int32 = 5:int32}}}}},
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.sin"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.5403:float64}}}
```

#### exp(x)

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int32 = 5:int32}}}}},
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 0.5:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.exp"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.6487:float64}}}
```

#### x^3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int32 = 5:int32}}}}},
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.5:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.pow"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        float = model.FloatValue{
                          float64 = 3.0:float64}}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 6.75:float64}}}
```

#### log(x)

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int32 = 5:int32}}}}},
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 2.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.log"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.5:float64}}}
```

#### cos(x)

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int32 = 5:int32}}}}},
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.cos"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.84147:float64}}}
```

#### sin(cos(x))

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int32 = 5:int32}}}}},
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.sin"}},
                    argument = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.cos"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.72161:float64}}}
```

#### x*sin(x)

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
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
                  int32 = 5:int32}}}}},
        argument = variables.replaceFreeTermVariable
            model.Name{"x"}
            model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 2.0:float64}}}
            (eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨model.Term⟩
              (λe:hydra.core.errors.Error. model.Term{
                  literal = model.Literal{
                    string = "differentiation failed"}})
              (λt:model.Term. t)
              (differentiation.differentiateTerm
                model.Name{"x"}
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.mul"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.sin"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}))}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 7.7004e-2:float64}}}
```

### gradient

#### add two variables

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.gradient
    model.Name{"Gradient"}
    [model.Name{"x"}, model.Name{"y"}]
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.addFloat64"}},
            argument = model.Term{
              variable = model.Name{"x"}}}},
        argument = model.Term{variable = model.Name{"y"}}}})
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"Gradient"},
      fields = [
        model.Field{
          name = model.Name{"x"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.math.addFloat64"}},
                  argument = model.Term{
                    literal = model.Literal{
                      float = model.FloatValue{
                        float64 = 1.0:float64}}}}},
              argument = model.Term{
                literal = model.Literal{
                  float = model.FloatValue{
                    float64 = 0.0:float64}}}}}},
        model.Field{
          name = model.Name{"y"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.math.addFloat64"}},
                  argument = model.Term{
                    literal = model.Literal{
                      float = model.FloatValue{
                        float64 = 0.0:float64}}}}},
              argument = model.Term{
                literal = model.Literal{
                  float = model.FloatValue{
                    float64 = 1.0:float64}}}}}}]}}
```

#### product of two variables

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.gradient
    model.Name{"Gradient"}
    [model.Name{"x"}, model.Name{"y"}]
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.mulFloat64"}},
            argument = model.Term{
              variable = model.Name{"x"}}}},
        argument = model.Term{variable = model.Name{"y"}}}})
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"Gradient"},
      fields = [
        model.Field{
          name = model.Name{"x"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.math.addFloat64"}},
                  argument = model.Term{
                    application = model.Application{
                      function = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"hydra.core.lib.math.mulFloat64"}},
                          argument = model.Term{
                            variable = model.Name{"x"}}}},
                      argument = model.Term{
                        literal = model.Literal{
                          float = model.FloatValue{
                            float64 = 0.0:float64}}}}}}},
              argument = model.Term{
                application = model.Application{
                  function = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"hydra.core.lib.math.mulFloat64"}},
                      argument = model.Term{
                        variable = model.Name{"y"}}}},
                  argument = model.Term{
                    literal = model.Literal{
                      float = model.FloatValue{
                        float64 = 1.0:float64}}}}}}}},
        model.Field{
          name = model.Name{"y"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.math.addFloat64"}},
                  argument = model.Term{
                    application = model.Application{
                      function = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"hydra.core.lib.math.mulFloat64"}},
                          argument = model.Term{
                            variable = model.Name{"x"}}}},
                      argument = model.Term{
                        literal = model.Literal{
                          float = model.FloatValue{
                            float64 = 1.0:float64}}}}}}},
              argument = model.Term{
                application = model.Application{
                  function = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"hydra.core.lib.math.mulFloat64"}},
                      argument = model.Term{
                        variable = model.Name{"y"}}}},
                  argument = model.Term{
                    literal = model.Literal{
                      float = model.FloatValue{
                        float64 = 0.0:float64}}}}}}}}]}}
```

#### single variable partial

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.gradient
    model.Name{"Gradient"}
    [model.Name{"x"}, model.Name{"y"}]
    model.Term{variable = model.Name{"x"}})
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"Gradient"},
      fields = [
        model.Field{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.0:float64}}}},
        model.Field{
          name = model.Name{"y"},
          term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}}]}}
```

#### constant

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "error")
  (λt:model.Term. print.model.term t)
  (differentiation.gradient
    model.Name{"Gradient"}
    [model.Name{"x"}, model.Name{"y"}]
    model.Term{literal = model.Literal{float = model.FloatValue{float64 = 7.0:float64}}})
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"Gradient"},
      fields = [
        model.Field{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}},
        model.Field{
          name = model.Name{"y"},
          term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}}]}}
```
