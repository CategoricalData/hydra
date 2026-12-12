<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.inference.algorithmW

Generated from the kernel test module `hydra.core.test.inference.algorithmW` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/inference/algorithmW.hydra`), which is the normative source.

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

## Algorithm W test cases

### STLC to System F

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
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{variable = model.Name{"t0"}}}},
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
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"foo"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"f"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### #4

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
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"x"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 0:int32}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### #5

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
            name = model.Name{"sng"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  list = [model.Term{variable = model.Name{"x"}}]}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"sng"}}}})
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

#### #6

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
            name = model.Name{"sng"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  list = [model.Term{variable = model.Name{"x"}}]}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          pair = (
              model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"sng"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 0:int32}}}}},
              model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"sng"}},
                  argument = model.Term{literal = model.Literal{string = "alice"}}}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      pair = model.PairType{
        first = model.Type{
          list = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}},
        second = model.Type{
          list = model.Type{
            literal = model.LiteralType{
              `string`}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### #7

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
            name = model.Name{"+"},
            term = model.Term{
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
                          variable = model.Name{"hydra.core.lib.math.negate"}},
                        argument = model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"+"}},
                                argument = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.math.negate"}},
                                    argument = model.Term{
                                      variable = model.Name{"x"}}}}}},
                            argument = model.Term{
                              variable = model.Name{"y"}}}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"+"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.negate"}},
                    argument = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.negate"}},
                        argument = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 0:int32}}}}}}}}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.math.negate"}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 0:int32}}}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{variable = model.Name{"t0"}},
    constraints = map{
      model.Name{"t0"} = model.TypeVariableConstraints{classes = set{model.TypeClassConstraint{simple = model.Name{"numeric"}}}}}}
```

#### #9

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
                              variable = model.Name{"f"}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 0:int32}}}}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        codomain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            codomain = model.Type{
              variable = model.Name{"t0"}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### #10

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
                              variable = model.Name{"f"}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 0:int32}}}}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"g"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"xx"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"yy"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"g"}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 0:int32}}}}},
                        argument = model.Term{
                          variable = model.Name{"xx"}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          pair = (model.Term{variable = model.Name{"f"}}, model.Term{variable = model.Name{"g"}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      pair = model.PairType{
        first = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            codomain = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  variable = model.Name{"t0"}}}}}},
        second = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            codomain = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  variable = model.Name{"t1"}}}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### #11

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
                              variable = model.Name{"g"}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 0:int32}}}}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"g"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"u"},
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
                              variable = model.Name{"f"}},
                            argument = model.Term{
                              variable = model.Name{"v"}}}},
                        argument = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 0:int32}}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          pair = (model.Term{variable = model.Name{"f"}}, model.Term{variable = model.Name{"g"}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}, model.Name{"t2"}, model.Name{"t3"}],
    body = model.Type{
      pair = model.PairType{
        first = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              variable = model.Name{"t0"}},
            codomain = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  variable = model.Name{"t1"}}}}}},
        second = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            codomain = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"t2"}},
                codomain = model.Type{
                  variable = model.Name{"t3"}}}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### #12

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
                              variable = model.Name{"g"}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 0:int32}}}}},
                        argument = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 0:int32}}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"g"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"u"},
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
                              variable = model.Name{"f"}},
                            argument = model.Term{
                              variable = model.Name{"v"}}}},
                        argument = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 0:int32}}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          pair = (model.Term{variable = model.Name{"f"}}, model.Term{variable = model.Name{"g"}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      pair = model.PairType{
        first = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            codomain = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  variable = model.Name{"t0"}}}}}},
        second = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            codomain = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  variable = model.Name{"t1"}}}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### #13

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
                              variable = model.Name{"g"}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 0:int32}}}}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"g"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"u"},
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
                              variable = model.Name{"f"}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 0:int32}}}}},
                        argument = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 0:int32}}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          pair = (model.Term{variable = model.Name{"f"}}, model.Term{variable = model.Name{"g"}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      pair = model.PairType{
        first = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            codomain = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  variable = model.Name{"t0"}}}}}},
        second = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            codomain = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  variable = model.Name{"t1"}}}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```
