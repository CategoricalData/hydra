<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.inference.algebraicTypes

Generated from the kernel test module `hydra.core.test.inference.algebraicTypes` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/inference/algebraicTypes.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.inference as inference
import hydra.core.lib.eithers as eithers
import hydra.core.lib.pairs as pairs
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
```

## Algebraic terms

### Collection primitives

#### maps.map applied to a function

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.maps.map"}},
        argument = model.Term{variable = model.Name{"hydra.core.lib.math.negate"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          map = model.MapType{
            keys = model.Type{
              variable = model.Name{"t0"}},
            values = model.Type{
              variable = model.Name{"t1"}}}},
        codomain = model.Type{
          map = model.MapType{
            keys = model.Type{
              variable = model.Name{"t0"}},
            values = model.Type{
              variable = model.Name{"t1"}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}},
      model.Name{"t1"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"numeric"}}}}}}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.maps.map"}},
        argument = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              list = [model.Term{variable = model.Name{"x"}}]}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          map = model.MapType{
            keys = model.Type{
              variable = model.Name{"t0"}},
            values = model.Type{
              variable = model.Name{"t1"}}}},
        codomain = model.Type{
          map = model.MapType{
            keys = model.Type{
              variable = model.Name{"t0"}},
            values = model.Type{
              list = model.Type{
                variable = model.Name{"t1"}}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

##### #3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.maps.map"}},
        argument = model.Term{
          variable = model.Name{"hydra.core.lib.sets.fromList"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          map = model.MapType{
            keys = model.Type{
              variable = model.Name{"t0"}},
            values = model.Type{
              list = model.Type{
                variable = model.Name{"t1"}}}}},
        codomain = model.Type{
          map = model.MapType{
            keys = model.Type{
              variable = model.Name{"t0"}},
            values = model.Type{
              set = model.Type{
                variable = model.Name{"t1"}}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}},
      model.Name{"t1"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

#### sets.map applied to a function

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.sets.map"}},
        argument = model.Term{variable = model.Name{"hydra.core.lib.math.negate"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          set = model.Type{
            variable = model.Name{"t0"}}},
        codomain = model.Type{
          set = model.Type{
            variable = model.Name{"t0"}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{
        classes = set{
          model.TypeClassConstraint{simple = model.Name{"numeric"}},
          model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.sets.map"}},
        argument = model.Term{variable = model.Name{"hydra.core.lib.lists.length"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          set = model.Type{
            list = model.Type{
              variable = model.Name{"t0"}}}},
        codomain = model.Type{
          set = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

#### Composing collection primitives in let

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.maps.map"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.sets.fromList"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          map = model.MapType{
            keys = model.Type{
              variable = model.Name{"t0"}},
            values = model.Type{
              list = model.Type{
                variable = model.Name{"t1"}}}}},
        codomain = model.Type{
          map = model.MapType{
            keys = model.Type{
              variable = model.Name{"t0"}},
            values = model.Type{
              set = model.Type{
                variable = model.Name{"t1"}}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}},
      model.Name{"t1"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.maps.map"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.sets.fromList"}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"g"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"f"}},
                argument = model.Term{
                  map = map{
                    model.Term{literal = model.Literal{string = "a"}} = model.Term{
                      list = [
                        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"g"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      map = model.MapType{
        keys = model.Type{literal = model.LiteralType{`string`}},
        values = model.Type{
          set = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Map operations in lambdas

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"m"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.maps.map"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.length"}}}},
            argument = model.Term{
              variable = model.Name{"m"}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          map = model.MapType{
            keys = model.Type{
              variable = model.Name{"t0"}},
            values = model.Type{
              list = model.Type{
                variable = model.Name{"t1"}}}}},
        codomain = model.Type{
          map = model.MapType{
            keys = model.Type{
              variable = model.Name{"t0"}},
            values = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"f"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"m"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.maps.map"}},
                    argument = model.Term{
                      variable = model.Name{"f"}}}},
                argument = model.Term{
                  variable = model.Name{"m"}}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}, model.Name{"t2"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              variable = model.Name{"t0"}},
            codomain = model.Type{
              variable = model.Name{"t1"}}}},
        codomain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              map = model.MapType{
                keys = model.Type{
                  variable = model.Name{"t2"}},
                values = model.Type{
                  variable = model.Name{"t0"}}}},
            codomain = model.Type{
              map = model.MapType{
                keys = model.Type{
                  variable = model.Name{"t2"}},
                values = model.Type{
                  variable = model.Name{"t1"}}}}}}}},
    constraints = map{
      model.Name{"t2"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

#### Fully applied collection conversions

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.sets.fromList"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.maps.map"}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.math.negate"}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.maps.fromList"}},
            argument = model.Term{
              list = [
                model.Term{
                  pair = (
                      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩}]}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      map = model.MapType{
        keys = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        values = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.maps.map"}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.sets.fromList"}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.maps.fromList"}},
            argument = model.Term{
              list = [
                model.Term{
                  pair = (
                      model.Term{literal = model.Literal{string = "a"}},
                      model.Term{
                        list = [
                          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]})⟨model.Term⟩⟨model.Term⟩}]}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      map = model.MapType{
        keys = model.Type{literal = model.LiteralType{`string`}},
        values = model.Type{
          set = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

### Either terms

#### Left values

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [
        model.Term{either = (left model.Term{literal = model.Literal{string = "error"}})⟨model.Term⟩⟨model.Term⟩},
        model.Term{
          either = (right model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩}]})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      list = model.Type{
        either = model.EitherType{
          left = model.Type{
            literal = model.LiteralType{
              `string`}},
          right = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{either = (left model.Term{literal = model.Literal{string = "error"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      either = model.EitherType{
        left = model.Type{literal = model.LiteralType{`string`}},
        right = model.Type{variable = model.Name{"t0"}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Right values

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [
        model.Term{
          either = (right model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩},
        model.Term{either = (left model.Term{literal = model.Literal{string = "error"}})⟨model.Term⟩⟨model.Term⟩}]})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      list = model.Type{
        either = model.EitherType{
          left = model.Type{
            literal = model.LiteralType{
              `string`}},
          right = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      either = (right model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      either = model.EitherType{
        left = model.Type{variable = model.Name{"t0"}},
        right = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Polymorphic either values

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{either = (left model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      either = model.EitherType{
        left = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}},
        right = model.Type{variable = model.Name{"t1"}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{either = (right model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      either = model.EitherType{
        left = model.Type{variable = model.Name{"t0"}},
        right = model.Type{
          list = model.Type{
            variable = model.Name{"t1"}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Nested either values

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [
        model.Term{
          either = (left model.Term{
              either = (left model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩},
        model.Term{
          either = (left model.Term{
              either = (right model.Term{literal = model.Literal{string = "nested"}})⟨model.Term⟩⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩},
        model.Term{either = (right model.Term{literal = model.Literal{boolean = true}})⟨model.Term⟩⟨model.Term⟩}]})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      list = model.Type{
        either = model.EitherType{
          left = model.Type{
            either = model.EitherType{
              left = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}},
              right = model.Type{
                literal = model.LiteralType{
                  `string`}}}},
          right = model.Type{
            literal = model.LiteralType{
              `boolean`}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [
        model.Term{
          either = (right model.Term{
              either = (left model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩},
        model.Term{
          either = (right model.Term{
              either = (right model.Term{literal = model.Literal{boolean = true}})⟨model.Term⟩⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩},
        model.Term{either = (left model.Term{literal = model.Literal{string = "foo"}})⟨model.Term⟩⟨model.Term⟩}]})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      list = model.Type{
        either = model.EitherType{
          left = model.Type{
            literal = model.LiteralType{
              `string`}},
          right = model.Type{
            either = model.EitherType{
              left = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}},
              right = model.Type{
                literal = model.LiteralType{
                  `boolean`}}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Either in lambda

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          either = (left model.Term{variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          either = model.EitherType{
            left = model.Type{
              variable = model.Name{"t0"}},
            right = model.Type{
              variable = model.Name{"t1"}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          either = (right model.Term{variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          either = model.EitherType{
            left = model.Type{
              variable = model.Name{"t1"}},
            right = model.Type{
              variable = model.Name{"t0"}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Either in data structures

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [
        model.Term{either = (left model.Term{literal = model.Literal{string = "error"}})⟨model.Term⟩⟨model.Term⟩},
        model.Term{
          either = (right model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩}]})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      list = model.Type{
        either = model.EitherType{
          left = model.Type{
            literal = model.LiteralType{
              `string`}},
          right = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (
          model.Term{
            list = [
              model.Term{either = (left model.Term{literal = model.Literal{string = "error"}})⟨model.Term⟩⟨model.Term⟩},
              model.Term{
                either = (right model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩}]},
          model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      pair = model.PairType{
        first = model.Type{
          list = model.Type{
            either = model.EitherType{
              left = model.Type{
                literal = model.LiteralType{
                  `string`}},
              right = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}},
        second = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

### Eliminations

#### List eliminations (folds)

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.foldl"}},
        argument = model.Term{variable = model.Name{"hydra.core.lib.math.add"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              list = model.Type{
                variable = model.Name{"t0"}}},
            codomain = model.Type{
              variable = model.Name{"t0"}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"numeric"}}}}}}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.foldl"}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.math.add"}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 0:int32}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          list = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}},
        codomain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.foldl"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Optional eliminations

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"m"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.optionals.match"}},
                    argument = model.Term{
                      variable = model.Name{"m"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.math.negate"}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          optional = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}},
        codomain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.optionals.match"}},
                argument = model.Term{
                  optional = given model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 137:int32}}}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{variable = model.Name{"hydra.core.lib.math.negate"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.optionals.match"}},
                argument = model.Term{
                  optional = none⟨model.Term⟩}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{variable = model.Name{"hydra.core.lib.math.negate"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #4

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.optionals.match"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}},
                argument = model.Term{
                  variable = model.Name{"x"}}}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.optionals.given"}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          optional = model.Type{
            variable = model.Name{"t0"}}},
        codomain = model.Type{
          optional = model.Type{
            variable = model.Name{"t0"}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #5

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"m"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.optionals.match"}},
                    argument = model.Term{
                      variable = model.Name{"m"}}}},
                argument = model.Term{
                  list = []⟨model.Term⟩}}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  list = [model.Term{variable = model.Name{"x"}}]}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          optional = model.Type{
            variable = model.Name{"t0"}}},
        codomain = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

### List terms

#### List of strings

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [model.Term{literal = model.Literal{string = "foo"}}, model.Term{literal = model.Literal{string = "bar"}}]})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{list = model.Type{literal = model.LiteralType{`string`}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### List of lists of strings

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [model.Term{list = [model.Term{literal = model.Literal{string = "foo"}}]}, model.Term{list = []⟨model.Term⟩}]})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{list = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Empty list

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{list = []⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{list = model.Type{variable = model.Name{"t0"}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### List containing an empty list

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{list = [model.Term{list = []⟨model.Term⟩}]})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{list = model.Type{list = model.Type{variable = model.Name{"t0"}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Lambda producing a polymorphic list

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{list = [model.Term{variable = model.Name{"x"}}]}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Lambda producing a list of integers

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          list = [
            model.Term{variable = model.Name{"x"}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        codomain = model.Type{
          list = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### List with repeated variables

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          list = [
            model.Term{variable = model.Name{"x"}},
            model.Term{literal = model.Literal{string = "foo"}},
            model.Term{variable = model.Name{"x"}}]}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            `string`}},
        codomain = model.Type{
          list = model.Type{
            literal = model.LiteralType{
              `string`}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

### Map terms

#### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      map = map{
        model.Term{literal = model.Literal{string = "firstName"}} = model.Term{literal = model.Literal{string = "Arthur"}},
        model.Term{literal = model.Literal{string = "lastName"}} = model.Term{literal = model.Literal{string = "Dent"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      map = model.MapType{
        keys = model.Type{literal = model.LiteralType{`string`}},
        values = model.Type{literal = model.LiteralType{`string`}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{map = map{}⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      map = model.MapType{
        keys = model.Type{variable = model.Name{"t0"}},
        values = model.Type{variable = model.Name{"t1"}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

#### #3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              map = map{
                model.Term{variable = model.Name{"x"}} = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.1:float64}}},
                model.Term{variable = model.Name{"y"}} = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.2:float64}}}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              variable = model.Name{"t0"}},
            codomain = model.Type{
              map = model.MapType{
                keys = model.Type{
                  variable = model.Name{"t0"}},
                values = model.Type{
                  literal = model.LiteralType{
                    float = model.FloatType{
                      `float64`}}}}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

### Optional terms

#### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      optional = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{optional = none⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{optional = model.Type{variable = model.Name{"t0"}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

### Pair terms

#### Monotyped pairs

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (
          model.Term{literal = model.Literal{string = "foo"}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      pair = model.PairType{
        first = model.Type{literal = model.LiteralType{`string`}},
        second = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (
          model.Term{literal = model.Literal{string = "foo"}},
          model.Term{
            list = [
              model.Term{literal = model.Literal{float = model.FloatValue{float32 = 42.0:float32}}},
              model.Term{literal = model.Literal{float = model.FloatValue{float32 = 137.0:float32}}}]})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      pair = model.PairType{
        first = model.Type{literal = model.LiteralType{`string`}},
        second = model.Type{
          list = model.Type{
            literal = model.LiteralType{
              float = model.FloatType{
                `float32`}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Polytyped pairs

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (model.Term{list = []⟨model.Term⟩}, model.Term{literal = model.Literal{string = "foo"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      pair = model.PairType{
        first = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}},
        second = model.Type{literal = model.LiteralType{`string`}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{pair = (model.Term{list = []⟨model.Term⟩}, model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      pair = model.PairType{
        first = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}},
        second = model.Type{
          list = model.Type{
            variable = model.Name{"t1"}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Nested pairs

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (
          model.Term{
            pair = (
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{string = "nested"}})⟨model.Term⟩⟨model.Term⟩},
          model.Term{literal = model.Literal{boolean = true}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      pair = model.PairType{
        first = model.Type{
          pair = model.PairType{
            first = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            second = model.Type{
              literal = model.LiteralType{
                `string`}}}},
        second = model.Type{literal = model.LiteralType{`boolean`}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (
          model.Term{literal = model.Literal{string = "foo"}},
          model.Term{
            pair = (
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                model.Term{list = [model.Term{literal = model.Literal{float = model.FloatValue{float32 = 42.0:float32}}}]})⟨model.Term⟩⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      pair = model.PairType{
        first = model.Type{literal = model.LiteralType{`string`}},
        second = model.Type{
          pair = model.PairType{
            first = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            second = model.Type{
              list = model.Type{
                literal = model.LiteralType{
                  float = model.FloatType{
                    `float32`}}}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Pairs in lambda

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          pair = (model.Term{variable = model.Name{"x"}}, model.Term{literal = model.Literal{string = "constant"}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          pair = model.PairType{
            first = model.Type{
              variable = model.Name{"t0"}},
            second = model.Type{
              literal = model.LiteralType{
                `string`}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"p"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          pair = (model.Term{variable = model.Name{"p"}}, model.Term{variable = model.Name{"p"}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          pair = model.PairType{
            first = model.Type{
              variable = model.Name{"t0"}},
            second = model.Type{
              variable = model.Name{"t0"}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Pairs in data structures

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [
        model.Term{
          pair = (
              model.Term{literal = model.Literal{string = "a"}},
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩},
        model.Term{
          pair = (
              model.Term{literal = model.Literal{string = "b"}},
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩}]})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      list = model.Type{
        pair = model.PairType{
          first = model.Type{
            literal = model.LiteralType{
              `string`}},
          second = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [
        model.Term{
          pair = (model.Term{list = []⟨model.Term⟩}, model.Term{literal = model.Literal{string = "foo"}})⟨model.Term⟩⟨model.Term⟩}]})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      list = model.Type{
        pair = model.PairType{
          first = model.Type{
            list = model.Type{
              variable = model.Name{"t0"}}},
          second = model.Type{
            literal = model.LiteralType{
              `string`}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Additional cases

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
          model.Term{literal = model.Literal{string = "foo"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      pair = model.PairType{
        first = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        second = model.Type{literal = model.LiteralType{`string`}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (model.Term{list = []⟨model.Term⟩}, model.Term{literal = model.Literal{string = "foo"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      pair = model.PairType{
        first = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}},
        second = model.Type{literal = model.LiteralType{`string`}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

##### #3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{pair = (model.Term{list = []⟨model.Term⟩}, model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      pair = model.PairType{
        first = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}},
        second = model.Type{
          list = model.Type{
            variable = model.Name{"t1"}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

### Set terms

#### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{set = set{model.Term{literal = model.Literal{boolean = true}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{set = model.Type{literal = model.LiteralType{`boolean`}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{set = set{model.Term{set = set{}⟨model.Term⟩}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{set = model.Type{set = model.Type{variable = model.Name{"t0"}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```
