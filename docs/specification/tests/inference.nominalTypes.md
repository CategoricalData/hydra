<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.inference.nominalTypes

Generated from the kernel test module `hydra.core.test.inference.nominalTypes` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/inference/nominalTypes.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.inference as inference
import hydra.core.lib.eithers as eithers
import hydra.core.lib.pairs as pairs
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.test.testGraph as testGraph
import hydra.core.test.testTerms as testTerms
import hydra.core.test.testTypes as testTypes
import hydra.core.testing as testing
```

## Nominal terms

### Case statements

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
      cases = model.CaseStatement{
        typeName = testTypes.testTypeSimpleNumberName,
        default = none⟨model.Term⟩,
        cases = [
          model.CaseAlternative{
            name = model.Name{"int"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}}},
          model.CaseAlternative{
            name = model.Name{"float"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}}}]}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          variable = testTypes.testTypeSimpleNumberName},
        codomain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}},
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
      cases = model.CaseStatement{
        typeName = testTypes.testTypeUnionMonomorphicName,
        default = none⟨model.Term⟩,
        cases = [
          model.CaseAlternative{
            name = model.Name{"bool"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"_"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    boolean = true}}}}},
          model.CaseAlternative{
            name = model.Name{"string"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"_"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    boolean = false}}}}},
          model.CaseAlternative{
            name = model.Name{"unit"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"_"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    boolean = false}}}}}]}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          variable = testTypes.testTypeUnionMonomorphicName},
        codomain = model.Type{
          literal = model.LiteralType{
            `boolean`}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

### Projections

#### Record eliminations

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
    model.Term{project = model.Projection{typeName = testTypes.testTypePersonName, fieldName = model.Name{"firstName"}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          variable = testTypes.testTypePersonName},
        codomain = model.Type{
          literal = model.LiteralType{
            `string`}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Pair projections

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
    model.Term{variable = model.Name{"hydra.core.lib.pairs.first"}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}, model.Name{"t1"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          pair = model.PairType{
            first = model.Type{
              variable = model.Name{"t0"}},
            second = model.Type{
              variable = model.Name{"t1"}}}},
        codomain = model.Type{variable = model.Name{"t0"}}}},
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
        function = model.Term{variable = model.Name{"hydra.core.lib.pairs.second"}},
        argument = model.Term{
          pair = (
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
              model.Term{literal = model.Literal{string = "foo"}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{literal = model.LiteralType{`string`}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

### Records

#### Simple records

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
      record = model.Record{
        typeName = testTypes.testTypeLatLonName,
        fields = [
          model.Field{
            name = model.Name{"lat"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 37.7749:float32}}}},
          model.Field{
            name = model.Name{"lon"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = -122.4194:float32}}}}]}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{variable = testTypes.testTypeLatLonName},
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
      record = model.Record{
        typeName = testTypes.testTypeLatLonPolyName,
        fields = [
          model.Field{
            name = model.Name{"lat"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 37.7749:float32}}}},
          model.Field{
            name = model.Name{"lon"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = -122.4194:float32}}}}]}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      application = model.ApplicationType{
        function = model.Type{
          variable = testTypes.testTypeLatLonPolyName},
        argument = model.Type{
          literal = model.LiteralType{
            float = model.FloatType{
              `float32`}}}}},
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
      lambda = model.Lambda{
        parameter = model.Name{"lon"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 37.7749:float32}}}},
              model.Field{name = model.Name{"lon"}, term = model.Term{variable = model.Name{"lon"}}}]}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            float = model.FloatType{
              `float32`}}},
        codomain = model.Type{
          application = model.ApplicationType{
            function = model.Type{
              variable = testTypes.testTypeLatLonPolyName},
            argument = model.Type{
              literal = model.LiteralType{
                float = model.FloatType{
                  `float32`}}}}}}},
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
        parameter = model.Name{"latlon"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{name = model.Name{"lat"}, term = model.Term{variable = model.Name{"latlon"}}},
              model.Field{name = model.Name{"lon"}, term = model.Term{variable = model.Name{"latlon"}}}]}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          application = model.ApplicationType{
            function = model.Type{
              variable = testTypes.testTypeLatLonPolyName},
            argument = model.Type{
              variable = model.Name{"t0"}}}}}},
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
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph testTerms.testDataArthur)
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{variable = testTypes.testTypePersonName},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Record instances of simply recursive record types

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
      record = model.Record{
        typeName = testTypes.testTypeIntListName,
        fields = [
          model.Field{
            name = model.Name{"head"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}},
          model.Field{
            name = model.Name{"tail"},
            term = model.Term{
              optional = given model.Term{
                  record = model.Record{
                    typeName = testTypes.testTypeIntListName,
                    fields = [
                      model.Field{
                        name = model.Name{"head"},
                        term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 43:int32}}}},
                      model.Field{name = model.Name{"tail"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}}]}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{variable = testTypes.testTypeIntListName},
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
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              record = model.Record{
                typeName = testTypes.testTypeIntListName,
                fields = [
                  model.Field{name = model.Name{"head"}, term = model.Term{variable = model.Name{"x"}}},
                  model.Field{
                    name = model.Name{"tail"},
                    term = model.Term{
                      optional = given model.Term{
                          record = model.Record{
                            typeName = testTypes.testTypeIntListName,
                            fields = [
                              model.Field{name = model.Name{"head"}, term = model.Term{variable = model.Name{"x"}}},
                              model.Field{name = model.Name{"tail"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}}]}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{variable = testTypes.testTypeIntListName},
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
      record = model.Record{
        typeName = testTypes.testTypeListName,
        fields = [
          model.Field{
            name = model.Name{"head"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}},
          model.Field{
            name = model.Name{"tail"},
            term = model.Term{
              optional = given model.Term{
                  record = model.Record{
                    typeName = testTypes.testTypeListName,
                    fields = [
                      model.Field{
                        name = model.Name{"head"},
                        term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 43:int32}}}},
                      model.Field{name = model.Name{"tail"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}}]}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      application = model.ApplicationType{
        function = model.Type{
          variable = testTypes.testTypeListName},
        argument = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}},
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
      application = model.Application{
        function = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              record = model.Record{
                typeName = testTypes.testTypeListName,
                fields = [
                  model.Field{name = model.Name{"head"}, term = model.Term{variable = model.Name{"x"}}},
                  model.Field{
                    name = model.Name{"tail"},
                    term = model.Term{
                      optional = given model.Term{
                          record = model.Record{
                            typeName = testTypes.testTypeListName,
                            fields = [
                              model.Field{name = model.Name{"head"}, term = model.Term{variable = model.Name{"x"}}},
                              model.Field{name = model.Name{"tail"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}}]}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      application = model.ApplicationType{
        function = model.Type{
          variable = testTypes.testTypeListName},
        argument = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}},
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
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeListName,
            fields = [
              model.Field{name = model.Name{"head"}, term = model.Term{variable = model.Name{"x"}}},
              model.Field{
                name = model.Name{"tail"},
                term = model.Term{
                  optional = given model.Term{
                      record = model.Record{
                        typeName = testTypes.testTypeListName,
                        fields = [
                          model.Field{name = model.Name{"head"}, term = model.Term{variable = model.Name{"x"}}},
                          model.Field{name = model.Name{"tail"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}}]}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          application = model.ApplicationType{
            function = model.Type{
              variable = testTypes.testTypeListName},
            argument = model.Type{
              variable = model.Name{"t0"}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Record instances of mutually recursive record types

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
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              record = model.Record{
                typeName = testTypes.testTypeBuddyListAName,
                fields = [
                  model.Field{name = model.Name{"head"}, term = model.Term{variable = model.Name{"x"}}},
                  model.Field{
                    name = model.Name{"tail"},
                    term = model.Term{
                      optional = given model.Term{
                          record = model.Record{
                            typeName = testTypes.testTypeBuddyListBName,
                            fields = [
                              model.Field{name = model.Name{"head"}, term = model.Term{variable = model.Name{"x"}}},
                              model.Field{name = model.Name{"tail"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}}]}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      application = model.ApplicationType{
        function = model.Type{
          variable = testTypes.testTypeBuddyListAName},
        argument = model.Type{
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
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeBuddyListAName,
            fields = [
              model.Field{name = model.Name{"head"}, term = model.Term{variable = model.Name{"x"}}},
              model.Field{
                name = model.Name{"tail"},
                term = model.Term{
                  optional = given model.Term{
                      record = model.Record{
                        typeName = testTypes.testTypeBuddyListBName,
                        fields = [
                          model.Field{name = model.Name{"head"}, term = model.Term{variable = model.Name{"x"}}},
                          model.Field{name = model.Name{"tail"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}}]}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"t0"}},
        codomain = model.Type{
          application = model.ApplicationType{
            function = model.Type{
              variable = testTypes.testTypeBuddyListAName},
            argument = model.Type{
              variable = model.Name{"t0"}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

### Variant terms

#### Variants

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
      inject = model.Injection{
        typeName = testTypes.testTypeTimestampName,
        field = model.Field{
          name = model.Name{"unixTimeMillis"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                uint64 = 1638200308368:uint64}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{variable = testTypes.testTypeTimestampName},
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
      inject = model.Injection{
        typeName = testTypes.testTypeUnionMonomorphicName,
        field = model.Field{
          name = model.Name{"string"},
          term = model.Term{literal = model.Literal{string = "bar"}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{variable = testTypes.testTypeUnionMonomorphicName},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Polymorphic and recursive variants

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
      inject = model.Injection{
        typeName = testTypes.testTypeUnionPolymorphicRecursiveName,
        field = model.Field{
          name = model.Name{"bool"},
          term = model.Term{literal = model.Literal{boolean = true}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = [model.Name{"t0"}],
    body = model.Type{
      application = model.ApplicationType{
        function = model.Type{
          variable = testTypes.testTypeUnionPolymorphicRecursiveName},
        argument = model.Type{
          variable = model.Name{"t0"}}}},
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
      inject = model.Injection{
        typeName = testTypes.testTypeUnionPolymorphicRecursiveName,
        field = model.Field{
          name = model.Name{"value"},
          term = model.Term{literal = model.Literal{string = "foo"}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      application = model.ApplicationType{
        function = model.Type{
          variable = testTypes.testTypeUnionPolymorphicRecursiveName},
        argument = model.Type{
          literal = model.LiteralType{
            `string`}}}},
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"other"},
            term = model.Term{
              inject = model.Injection{
                typeName = testTypes.testTypeUnionPolymorphicRecursiveName,
                field = model.Field{
                  name = model.Name{"value"},
                  term = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          inject = model.Injection{
            typeName = testTypes.testTypeUnionPolymorphicRecursiveName,
            field = model.Field{
              name = model.Name{"other"},
              term = model.Term{
                variable = model.Name{"other"}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      application = model.ApplicationType{
        function = model.Type{
          variable = testTypes.testTypeUnionPolymorphicRecursiveName},
        argument = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

### Wrapper introductions and eliminations

#### Wrapper introductions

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
      wrap = model.WrappedTerm{
        typeName = testTypes.testTypeStringAliasName,
        body = model.Term{literal = model.Literal{string = "foo"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{variable = testTypes.testTypeStringAliasName},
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
        parameter = model.Name{"v"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          wrap = model.WrappedTerm{
            typeName = testTypes.testTypeStringAliasName,
            body = model.Term{
              variable = model.Name{"v"}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            `string`}},
        codomain = model.Type{
          variable = testTypes.testTypeStringAliasName}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Wrapper eliminations

##### #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR: " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.typeScheme
      (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
        (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
          result)))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{unwrap = testTypes.testTypeStringAliasName})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          variable = testTypes.testTypeStringAliasName},
        codomain = model.Type{
          literal = model.LiteralType{
            `string`}}}},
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
        function = model.Term{unwrap = testTypes.testTypeStringAliasName},
        argument = model.Term{
          wrap = model.WrappedTerm{
            typeName = testTypes.testTypeStringAliasName,
            body = model.Term{
              literal = model.Literal{
                string = "foo"}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{literal = model.LiteralType{`string`}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```
