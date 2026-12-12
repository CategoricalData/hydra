<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.inference.classes

Generated from the kernel test module `hydra.core.test.inference.classes` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/inference/classes.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.inference as inference
import hydra.core.lib.eithers as eithers
import hydra.core.lib.pairs as pairs
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.test.testGraph as testGraph
import hydra.core.test.testTypes as testTypes
import hydra.core.testing as testing
```

## Type classes

### Monomorphic (constraints vanish)

#### Map operations with concrete types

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
          variable = model.Name{"hydra.core.lib.maps.fromList"}},
        argument = model.Term{
          list = [
            model.Term{
              pair = (
                  model.Term{literal = model.Literal{string = "a"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩}]}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      map = model.MapType{
        keys = model.Type{literal = model.LiteralType{`string`}},
        values = model.Type{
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
              variable = model.Name{"hydra.core.lib.maps.lookup"}},
            argument = model.Term{
              literal = model.Literal{
                string = "k"}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.maps.singleton"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "k"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}}}})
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
                  variable = model.Name{"hydra.core.lib.maps.insert"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "k"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{variable = model.Name{"hydra.core.lib.maps.empty"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      map = model.MapType{
        keys = model.Type{literal = model.LiteralType{`string`}},
        values = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Set operations with concrete types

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
              variable = model.Name{"hydra.core.lib.sets.member"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.sets.singleton"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{literal = model.LiteralType{`boolean`}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Equality operations with concrete types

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
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 2:int32}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{literal = model.LiteralType{`boolean`}},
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
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a"}}}},
        argument = model.Term{literal = model.Literal{string = "b"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{variable = model.Name{"hydra.core.util.Comparison"}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### List operations with concrete types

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
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.sort"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      list = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

### Primitive references with constraints

#### Map primitives (ordering on key type)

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
    model.Term{variable = model.Name{"hydra.core.lib.maps.fromList"}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          list = model.Type{
            pair = model.PairType{
              first = model.Type{
                variable = model.Name{"t0"}},
              second = model.Type{
                variable = model.Name{"t1"}}}}},
        codomain = model.Type{
          map = model.MapType{
            keys = model.Type{
              variable = model.Name{"t0"}},
            values = model.Type{
              variable = model.Name{"t1"}}}}}},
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
    model.Term{variable = model.Name{"hydra.core.lib.maps.lookup"}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              map = model.MapType{
                keys = model.Type{
                  variable = model.Name{"t0"}},
                values = model.Type{
                  variable = model.Name{"t1"}}}},
            codomain = model.Type{
              optional = model.Type{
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
    model.Term{variable = model.Name{"hydra.core.lib.maps.insert"}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              variable = model.Name{"t1"}},
            codomain = model.Type{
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
                      variable = model.Name{"t1"}}}}}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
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
    model.Term{variable = model.Name{"hydra.core.lib.maps.map"}})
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
    model.Term{variable = model.Name{"hydra.core.lib.maps.empty"}})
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

#### Set primitives (ordering on element type)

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
    model.Term{variable = model.Name{"hydra.core.lib.sets.fromList"}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}},
        codomain = model.Type{
          set = model.Type{
            variable = model.Name{"t0"}}}}},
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
    model.Term{variable = model.Name{"hydra.core.lib.sets.member"}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              set = model.Type{
                variable = model.Name{"t0"}}},
            codomain = model.Type{
              literal = model.LiteralType{
                `boolean`}}}}}},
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
    model.Term{variable = model.Name{"hydra.core.lib.sets.insert"}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              set = model.Type{
                variable = model.Name{"t0"}}},
            codomain = model.Type{
              set = model.Type{
                variable = model.Name{"t0"}}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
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
    model.Term{variable = model.Name{"hydra.core.lib.sets.map"}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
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
              set = model.Type{
                variable = model.Name{"t0"}}},
            codomain = model.Type{
              set = model.Type{
                variable = model.Name{"t1"}}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}},
      model.Name{"t1"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

#### Equality primitives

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
    model.Term{variable = model.Name{"hydra.core.lib.equality.equal"}})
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
              literal = model.LiteralType{
                `boolean`}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"equality"}}}}}}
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
    model.Term{variable = model.Name{"hydra.core.lib.ordering.compare"}})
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
              variable = model.Name{"hydra.core.util.Comparison"}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

#### Numeric primitives (numeric on argument type)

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
    model.Term{variable = model.Name{"hydra.core.lib.math.add"}})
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
    model.Term{variable = model.Name{"hydra.core.lib.math.sub"}})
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
              variable = model.Name{"t0"}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"numeric"}}}}}}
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
    model.Term{variable = model.Name{"hydra.core.lib.math.mul"}})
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
              variable = model.Name{"t0"}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"numeric"}}}}}}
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
    model.Term{variable = model.Name{"hydra.core.lib.math.negate"}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{variable = model.Name{"t0"}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"numeric"}}}}}}
```

#### List primitives with constraints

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
    model.Term{variable = model.Name{"hydra.core.lib.lists.sort"}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}},
        codomain = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}}}},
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
    model.Term{variable = model.Name{"hydra.core.lib.lists.distinct"}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}},
        codomain = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"equality"}}}}}}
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
    model.Term{variable = model.Name{"hydra.core.lib.lists.member"}})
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
              literal = model.LiteralType{
                `boolean`}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"equality"}}}}}}
```

### Partial application preserving constraints

#### Map partial application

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
        parameter = model.Name{"k"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.maps.lookup"}},
            argument = model.Term{
              variable = model.Name{"k"}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              map = model.MapType{
                keys = model.Type{
                  variable = model.Name{"t0"}},
                values = model.Type{
                  variable = model.Name{"t1"}}}},
            codomain = model.Type{
              optional = model.Type{
                variable = model.Name{"t1"}}}}}}},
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
        parameter = model.Name{"k"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"v"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.maps.singleton"}},
                    argument = model.Term{
                      variable = model.Name{"k"}}}},
                argument = model.Term{
                  variable = model.Name{"v"}}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              variable = model.Name{"t1"}},
            codomain = model.Type{
              map = model.MapType{
                keys = model.Type{
                  variable = model.Name{"t0"}},
                values = model.Type{
                  variable = model.Name{"t1"}}}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

#### Set partial application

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
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.sets.member"}},
            argument = model.Term{
              variable = model.Name{"x"}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              set = model.Type{
                variable = model.Name{"t0"}}},
            codomain = model.Type{
              literal = model.LiteralType{
                `boolean`}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

#### Equality partial application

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
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.equality.equal"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}},
                argument = model.Term{
                  variable = model.Name{"y"}}}}}}}})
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
              literal = model.LiteralType{
                `boolean`}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"equality"}}}}}}
```

#### Partial application fixing the constrained variable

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
        parameter = model.Name{"v"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.maps.singleton"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "key"}}}},
            argument = model.Term{
              variable = model.Name{"v"}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          map = model.MapType{
            keys = model.Type{
              literal = model.LiteralType{
                `string`}},
            values = model.Type{
              variable = model.Name{"t0"}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

### Let binding constraint propagation

#### Simple let-bound wrappers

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
            name = model.Name{"lookup"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"k"},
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
                              variable = model.Name{"hydra.core.lib.maps.lookup"}},
                            argument = model.Term{
                              variable = model.Name{"k"}}}},
                        argument = model.Term{
                          variable = model.Name{"m"}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"lookup"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              map = model.MapType{
                keys = model.Type{
                  variable = model.Name{"t0"}},
                values = model.Type{
                  variable = model.Name{"t1"}}}},
            codomain = model.Type{
              optional = model.Type{
                variable = model.Name{"t1"}}}}}}},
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"member"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"s"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.sets.member"}},
                            argument = model.Term{
                              variable = model.Name{"x"}}}},
                        argument = model.Term{
                          variable = model.Name{"s"}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"member"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              set = model.Type{
                variable = model.Name{"t0"}}},
            codomain = model.Type{
              literal = model.LiteralType{
                `boolean`}}}}}},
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"fromList"},
            term = model.Term{variable = model.Name{"hydra.core.lib.maps.fromList"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"fromList"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          list = model.Type{
            pair = model.PairType{
              first = model.Type{
                variable = model.Name{"t0"}},
              second = model.Type{
                variable = model.Name{"t1"}}}}},
        codomain = model.Type{
          map = model.MapType{
            keys = model.Type{
              variable = model.Name{"t0"}},
            values = model.Type{
              variable = model.Name{"t1"}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

#### Let-bound with partial instantiation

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
                          variable = model.Name{"hydra.core.lib.math.negate"}}}},
                    argument = model.Term{
                      variable = model.Name{"m"}}}}}},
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"xs"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.sets.fromList"}},
                    argument = model.Term{
                      variable = model.Name{"xs"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}},
        codomain = model.Type{
          set = model.Type{
            variable = model.Name{"t0"}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

#### Multiple uses of a constrained let binding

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
            term = model.Term{variable = model.Name{"hydra.core.lib.maps.fromList"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          pair = (
              model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"f"}},
                  argument = model.Term{
                    list = [
                      model.Term{
                        pair = (
                            model.Term{literal = model.Literal{string = "a"}},
                            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩}]}}},
              model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"f"}},
                  argument = model.Term{
                    list = [
                      model.Term{
                        pair = (model.Term{literal = model.Literal{boolean = true}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩}]}}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      pair = model.PairType{
        first = model.Type{
          map = model.MapType{
            keys = model.Type{
              literal = model.LiteralType{
                `string`}},
            values = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}},
        second = model.Type{
          map = model.MapType{
            keys = model.Type{
              literal = model.LiteralType{
                `boolean`}},
            values = model.Type{
              literal = model.LiteralType{
                `string`}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

### Composition and constraint merging

#### Composing constrained primitives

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
        parameter = model.Name{"xs"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.maps.fromList"}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.lists.map"}},
                    argument = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}}}}},
                argument = model.Term{
                  variable = model.Name{"xs"}}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}},
        codomain = model.Type{
          map = model.MapType{
            keys = model.Type{
              variable = model.Name{"t0"}},
            values = model.Type{
              variable = model.Name{"t0"}}}}}},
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
            parameter = model.Name{"xs"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.sets.fromList"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.lists.map"}},
                        argument = model.Term{
                          variable = model.Name{"f"}}}},
                    argument = model.Term{
                      variable = model.Name{"xs"}}}}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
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
              list = model.Type{
                variable = model.Name{"t0"}}},
            codomain = model.Type{
              set = model.Type{
                variable = model.Name{"t1"}}}}}}},
    constraints = map{
      model.Name{"t1"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

#### Composing map and sort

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
                  variable = model.Name{"hydra.core.lib.lists.sort"}}}},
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
              list = model.Type{
                variable = model.Name{"t1"}}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}},
      model.Name{"t1"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

#### Constraint propagation through a function argument's domain position (#702)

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
        parameter = model.Name{"fk"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"fv"},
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
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.maps.bimap"}},
                            argument = model.Term{
                              variable = model.Name{"fk"}}}},
                        argument = model.Term{
                          variable = model.Name{"fv"}}}},
                    argument = model.Term{
                      variable = model.Name{"m"}}}}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}, model.Name{"t2"}, model.Name{"t3"}],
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
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"t2"}},
                codomain = model.Type{
                  variable = model.Name{"t3"}}}},
            codomain = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  map = model.MapType{
                    keys = model.Type{
                      variable = model.Name{"t0"}},
                    values = model.Type{
                      variable = model.Name{"t2"}}}},
                codomain = model.Type{
                  map = model.MapType{
                    keys = model.Type{
                      variable = model.Name{"t1"}},
                    values = model.Type{
                      variable = model.Name{"t3"}}}}}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}},
      model.Name{"t1"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

### Nested containers

#### Maps of sets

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
                  variable = model.Name{"hydra.core.lib.sets.fromList"}}}},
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
              set = model.Type{
                variable = model.Name{"t1"}}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}},
      model.Name{"t1"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

#### Sets of sets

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
        parameter = model.Name{"xss"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.sets.map"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.sets.fromList"}}}},
            argument = model.Term{
              variable = model.Name{"xss"}}}}}})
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
            set = model.Type{
              variable = model.Name{"t0"}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

#### Map from sorted list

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
        parameter = model.Name{"xs"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.maps.fromList"}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.lists.map"}},
                    argument = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          pair = (
                              model.Term{variable = model.Name{"x"}},
                              model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    variable = model.Name{"hydra.core.lib.sets.singleton"}},
                                  argument = model.Term{variable = model.Name{"x"}}}})⟨model.Term⟩⟨model.Term⟩}}}}},
                argument = model.Term{
                  variable = model.Name{"xs"}}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}},
        codomain = model.Type{
          map = model.MapType{
            keys = model.Type{
              variable = model.Name{"t0"}},
            values = model.Type{
              set = model.Type{
                variable = model.Name{"t0"}}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

### Collection term constraints

#### Set literals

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
        body = model.Term{set = set{model.Term{variable = model.Name{"x"}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          set = model.Type{
            variable = model.Name{"t0"}}}}},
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
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              set = set{
                model.Term{variable = model.Name{"x"}},
                model.Term{variable = model.Name{"y"}}}}}}}})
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
              set = model.Type{
                variable = model.Name{"t0"}}}}}}},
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
      set = set{
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Map literals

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
        parameter = model.Name{"k"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"v"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              map = map{
                model.Term{variable = model.Name{"k"}} = model.Term{variable = model.Name{"v"}}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              variable = model.Name{"t1"}},
            codomain = model.Type{
              map = model.MapType{
                keys = model.Type{
                  variable = model.Name{"t0"}},
                values = model.Type{
                  variable = model.Name{"t1"}}}}}}}},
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
      map = map{
        model.Term{literal = model.Literal{string = "a"}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      map = model.MapType{
        keys = model.Type{literal = model.LiteralType{`string`}},
        values = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Collection terms with primitives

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
          set = set{
            model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"hydra.core.lib.math.negate"}},
                argument = model.Term{variable = model.Name{"x"}}}},
            model.Term{variable = model.Name{"x"}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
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
      lambda = model.Lambda{
        parameter = model.Name{"k"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          map = map{
            model.Term{variable = model.Name{"k"}} = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"hydra.core.lib.lists.sort"}},
                argument = model.Term{list = [model.Term{variable = model.Name{"k"}}]}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          map = model.MapType{
            keys = model.Type{
              variable = model.Name{"t0"}},
            values = model.Type{
              list = model.Type{
                variable = model.Name{"t0"}}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

#### Constraint propagation through collection elements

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
        parameter = model.Name{"xs"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          map = map{
            model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"hydra.core.lib.lists.length"}},
                argument = model.Term{variable = model.Name{"xs"}}}} = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.sets.fromList"}},
                argument = model.Term{variable = model.Name{"xs"}}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}},
        codomain = model.Type{
          map = model.MapType{
            keys = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            values = model.Type{
              set = model.Type{
                variable = model.Name{"t0"}}}}}}},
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
    model.Term{list = [model.Term{variable = model.Name{"hydra.core.lib.lists.sort"}}]})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      list = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            list = model.Type{
              variable = model.Name{"t0"}}},
          codomain = model.Type{
            list = model.Type{
              variable = model.Name{"t0"}}}}}},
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
      pair = (
          model.Term{variable = model.Name{"hydra.core.lib.sets.fromList"}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      pair = model.PairType{
        first = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              list = model.Type{
                variable = model.Name{"t0"}}},
            codomain = model.Type{
              set = model.Type{
                variable = model.Name{"t0"}}}}},
        second = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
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
        parameter = model.Name{"xs"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          set = set{
            model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.sets.fromList"}},
                argument = model.Term{variable = model.Name{"xs"}}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}},
        codomain = model.Type{
          set = model.Type{
            set = model.Type{
              variable = model.Name{"t0"}}}}}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"ordering"}}}}}}
```

### Comparability

#### Function types are not comparable

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "FAIL")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat2
      "unexpected: "
      (print.model.typeScheme
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.add"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}}}}}}}},
        argument = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.add"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}}}}}}}})
expected: "FAIL"
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "FAIL")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat2
      "unexpected: "
      (print.model.typeScheme
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.ordering.compare"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}},
        argument = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              variable = model.Name{"x"}}}}}})
expected: "FAIL"
```

##### #3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "FAIL")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat2
      "unexpected: "
      (print.model.typeScheme
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.maps.singleton"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.add"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}}}}}}}},
        argument = model.Term{literal = model.Literal{string = "v"}}}})
expected: "FAIL"
```

#### Nested function types are not comparable

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "FAIL")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat2
      "unexpected: "
      (print.model.typeScheme
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.sets.singleton"}},
        argument = model.Term{
          pair = (
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
              model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"hydra.core.lib.math.add"}},
                          argument = model.Term{
                            variable = model.Name{"x"}}}},
                      argument = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 1:int32}}}}}}})⟨model.Term⟩⟨model.Term⟩}}})
expected: "FAIL"
```

##### #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "FAIL")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat2
      "unexpected: "
      (print.model.typeScheme
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"y"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.sets.singleton"}},
            argument = model.Term{
              pair = (
                  model.Term{variable = model.Name{"y"}},
                  model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            application = model.Application{
                              function = model.Term{
                                variable = model.Name{"hydra.core.lib.math.add"}},
                              argument = model.Term{
                                variable = model.Name{"x"}}}},
                          argument = model.Term{
                            literal = model.Literal{
                              integer = model.IntegerValue{
                                int32 = 1:int32}}}}}}})⟨model.Term⟩⟨model.Term⟩}}}}})
expected: "FAIL"
```

##### #3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "FAIL")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat2
      "unexpected: "
      (print.model.typeScheme
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.sets.singleton"}},
        argument = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.math.add"}},
                            argument = model.Term{
                              variable = model.Name{"x"}}}},
                        argument = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 1:int32}}}}}}}},
              model.Field{
                name = model.Name{"lon"},
                term = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.math.add"}},
                            argument = model.Term{
                              variable = model.Name{"x"}}}},
                        argument = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 1:int32}}}}}}}}]}}}})
expected: "FAIL"
```

#### Comparable types are accepted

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
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.maps.singleton"}},
            argument = model.Term{
              literal = model.Literal{
                string = "k"}}}},
        argument = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.add"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      map = model.MapType{
        keys = model.Type{literal = model.LiteralType{`string`}},
        values = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            codomain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}}}},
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
          variable = model.Name{"hydra.core.lib.sets.singleton"}},
        argument = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 1.0:float32}}}},
              model.Field{
                name = model.Name{"lon"},
                term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 2.0:float32}}}}]}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      set = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            variable = testTypes.testTypeLatLonPolyName},
          argument = model.Type{
            literal = model.LiteralType{
              float = model.FloatType{
                `float32`}}}}}},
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
          variable = model.Name{"hydra.core.lib.sets.singleton"}},
        argument = model.Term{
          pair = (
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
              model.Term{literal = model.Literal{string = "a"}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      set = model.Type{
        pair = model.PairType{
          first = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}},
          second = model.Type{
            literal = model.LiteralType{
              `string`}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```
