<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.checking.nominalTypes

Generated from the kernel test module `hydra.core.test.checking.nominalTypes` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/checking/nominalTypes.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.inference as inference
import hydra.core.lib.eithers as eithers
import hydra.core.lib.pairs as pairs
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.scoping as scoping
import hydra.core.test.testGraph as testGraph
import hydra.core.test.testTypes as testTypes
import hydra.core.testing as testing
```

## Nominal types

### Records

#### Monomorphic records

##### latlon record

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      record = model.Record{
        typeName = model.Name{"LatLon"},
        fields = [
          model.Field{
            name = model.Name{"lat"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 19.5429:float32}}}},
          model.Field{
            name = model.Name{"lon"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = -155.6659:float32}}}}]}})
expected: print.model.type model.Type{variable = model.Name{"LatLon"}}
```

##### latlon with variable

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          record = model.Record{
            typeName = model.Name{"LatLon"},
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 19.5429:float32}}}},
              model.Field{name = model.Name{"lon"}, term = model.Term{variable = model.Name{"x"}}}]}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        literal = model.LiteralType{
          float = model.FloatType{
            `float32`}}},
      codomain = model.Type{variable = model.Name{"LatLon"}}}}
```

##### person record

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      record = model.Record{
        typeName = model.Name{"Person"},
        fields = [
          model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}})
expected: print.model.type model.Type{variable = model.Name{"Person"}}
```

##### empty record

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{record = model.Record{typeName = model.Name{"Unit"}, fields = []⟨model.Field⟩}})
expected: print.model.type model.Type{variable = model.Name{"Unit"}}
```

##### person with variables

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"name"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"age"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              record = model.Record{
                typeName = model.Name{"Person"},
                fields = [
                  model.Field{name = model.Name{"firstName"}, term = model.Term{variable = model.Name{"name"}}},
                  model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Doe"}}},
                  model.Field{name = model.Name{"age"}, term = model.Term{variable = model.Name{"age"}}}]}}}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{literal = model.LiteralType{`string`}},
      codomain = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}},
          codomain = model.Type{
            variable = model.Name{"Person"}}}}}}
```

#### Polymorphic records

##### latlon poly float

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      record = model.Record{
        typeName = model.Name{"LatLonPoly"},
        fields = [
          model.Field{
            name = model.Name{"lat"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 19.5429:float32}}}},
          model.Field{
            name = model.Name{"lon"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = -155.6659:float32}}}}]}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{variable = model.Name{"LatLonPoly"}},
      argument = model.Type{
        literal = model.LiteralType{
          float = model.FloatType{
            `float32`}}}}}
```

##### latlon poly int64

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      record = model.Record{
        typeName = model.Name{"LatLonPoly"},
        fields = [
          model.Field{
            name = model.Name{"lat"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 195429:int64}}}},
          model.Field{
            name = model.Name{"lon"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = -1556659:int64}}}}]}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{variable = model.Name{"LatLonPoly"}},
      argument = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int64`}}}}}
```

##### latlon poly variable

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          record = model.Record{
            typeName = model.Name{"LatLonPoly"},
            fields = [
              model.Field{name = model.Name{"lat"}, term = model.Term{variable = model.Name{"x"}}},
              model.Field{name = model.Name{"lon"}, term = model.Term{variable = model.Name{"x"}}}]}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = model.Name{"LatLonPoly"}},
              argument = model.Type{
                variable = model.Name{"t0"}}}}}}}}
```

##### buddylist string

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      record = model.Record{
        typeName = model.Name{"BuddyListA"},
        fields = [
          model.Field{name = model.Name{"head"}, term = model.Term{literal = model.Literal{string = "first"}}},
          model.Field{name = model.Name{"tail"}, term = model.Term{optional = none⟨model.Term⟩}}]}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{variable = model.Name{"BuddyListA"}},
      argument = model.Type{literal = model.LiteralType{`string`}}}}
```

##### buddylist variable

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          record = model.Record{
            typeName = model.Name{"BuddyListA"},
            fields = [
              model.Field{name = model.Name{"head"}, term = model.Term{variable = model.Name{"x"}}},
              model.Field{name = model.Name{"tail"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = model.Name{"BuddyListA"}},
              argument = model.Type{
                variable = model.Name{"t0"}}}}}}}}
```

#### Records in complex contexts

##### records in tuple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (
          model.Term{
            record = model.Record{
              typeName = model.Name{"Person"},
              fields = [
                model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Bob"}}},
                model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Jones"}}},
                model.Field{
                  name = model.Name{"age"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 25:int32}}}}]}},
          model.Term{
            record = model.Record{
              typeName = model.Name{"LatLon"},
              fields = [
                model.Field{
                  name = model.Name{"lat"},
                  term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 1.0:float32}}}},
                model.Field{
                  name = model.Name{"lon"},
                  term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 2.0:float32}}}}]}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{variable = model.Name{"Person"}},
      second = model.Type{variable = model.Name{"LatLon"}}}}
```

##### poly records in tuple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (
          model.Term{
            record = model.Record{
              typeName = model.Name{"LatLonPoly"},
              fields = [
                model.Field{
                  name = model.Name{"lat"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
                model.Field{
                  name = model.Name{"lon"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}]}},
          model.Term{
            record = model.Record{
              typeName = model.Name{"BuddyListA"},
              fields = [
                model.Field{name = model.Name{"head"}, term = model.Term{literal = model.Literal{string = "test"}}},
                model.Field{name = model.Name{"tail"}, term = model.Term{optional = none⟨model.Term⟩}}]}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            variable = model.Name{"LatLonPoly"}},
          argument = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}},
      second = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            variable = model.Name{"BuddyListA"}},
          argument = model.Type{
            literal = model.LiteralType{
              `string`}}}}}}
```

##### recursive record

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      record = model.Record{
        typeName = model.Name{"IntList"},
        fields = [
          model.Field{
            name = model.Name{"head"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}},
          model.Field{
            name = model.Name{"tail"},
            term = model.Term{
              optional = given model.Term{
                  record = model.Record{
                    typeName = model.Name{"IntList"},
                    fields = [
                      model.Field{
                        name = model.Name{"head"},
                        term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 43:int32}}}},
                      model.Field{name = model.Name{"tail"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}}]}})
expected: print.model.type model.Type{variable = model.Name{"IntList"}}
```

#### Multi-parameter polymorphic records

##### triple with three monomorphic types

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      record = model.Record{
        typeName = model.Name{"Triple"},
        fields = [
          model.Field{
            name = model.Name{"first"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
          model.Field{name = model.Name{"second"}, term = model.Term{literal = model.Literal{string = "middle"}}},
          model.Field{name = model.Name{"third"}, term = model.Term{literal = model.Literal{boolean = true}}}]}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = model.Name{"Triple"}},
              argument = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}},
          argument = model.Type{
            literal = model.LiteralType{
              `string`}}}},
      argument = model.Type{literal = model.LiteralType{`boolean`}}}}
```

##### triple with PersonOrSomething containing map

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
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
              record = model.Record{
                typeName = model.Name{"Triple"},
                fields = [
                  model.Field{name = model.Name{"first"}, term = model.Term{literal = model.Literal{string = "prefix"}}},
                  model.Field{
                    name = model.Name{"second"},
                    term = model.Term{
                      inject = model.Injection{
                        typeName = testTypes.testTypePersonOrSomethingName,
                        field = model.Field{
                          name = model.Name{"other"},
                          term = model.Term{
                            map = map{
                              model.Term{variable = model.Name{"k"}} = model.Term{variable = model.Name{"v"}}}}}}}},
                  model.Field{
                    name = model.Name{"third"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 999:int32}}}}]}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"t1"},
          body = model.Type{
            function = model.FunctionType{
              domain = model.Type{
                variable = model.Name{"t0"}},
              codomain = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t1"}},
                  codomain = model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        application = model.ApplicationType{
                          function = model.Type{
                            application = model.ApplicationType{
                              function = model.Type{
                                variable = model.Name{"Triple"}},
                              argument = model.Type{
                                literal = model.LiteralType{
                                  `string`}}}},
                          argument = model.Type{
                            application = model.ApplicationType{
                              function = model.Type{
                                variable = model.Name{"PersonOrSomething"}},
                              argument = model.Type{
                                map = model.MapType{
                                  keys = model.Type{
                                    variable = model.Name{"t0"}},
                                  values = model.Type{
                                    variable = model.Name{"t1"}}}}}}}},
                      argument = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}}}}}}}}
```

### Unions

#### Simple union injections

##### inject into Comparison lessThan variant

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeComparisonName,
        field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}})
expected: print.model.type model.Type{variable = testTypes.testTypeComparisonName}
```

##### inject into Comparison equalTo variant

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeComparisonName,
        field = model.Field{name = model.Name{"equalTo"}, term = model.Term{`unit`}}}})
expected: print.model.type model.Type{variable = testTypes.testTypeComparisonName}
```

##### inject into Comparison greaterThan variant

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeComparisonName,
        field = model.Field{name = model.Name{"greaterThan"}, term = model.Term{`unit`}}}})
expected: print.model.type model.Type{variable = testTypes.testTypeComparisonName}
```

#### Union injections with data

##### inject into Number int variant

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"int"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}})
expected: print.model.type model.Type{variable = testTypes.testTypeNumberName}
```

##### inject into Number float variant

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"float"},
          term = model.Term{
            literal = model.Literal{
              float = model.FloatValue{
                float32 = 3.14:float32}}}}}})
expected: print.model.type model.Type{variable = testTypes.testTypeNumberName}
```

##### inject into Timestamp unixTimeMillis variant

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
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
                uint64 = 1609459200000:uint64}}}}}})
expected: print.model.type model.Type{variable = testTypes.testTypeTimestampName}
```

##### inject into Timestamp date variant

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeTimestampName,
        field = model.Field{
          name = model.Name{"date"},
          term = model.Term{
            literal = model.Literal{
              string = "2021-01-01"}}}}})
expected: print.model.type model.Type{variable = testTypes.testTypeTimestampName}
```

#### Polymorphic union injections

##### inject person into PersonOrSomething

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypePersonOrSomethingName,
        field = model.Field{
          name = model.Name{"person"},
          term = model.Term{
            record = model.Record{
              typeName = testTypes.testTypePersonName,
              fields = [
                model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
                model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
                model.Field{
                  name = model.Name{"age"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            variable = testTypes.testTypePersonOrSomethingName},
          argument = model.Type{
            variable = model.Name{"t0"}}}}}}
```

##### inject string into PersonOrSomething other variant

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypePersonOrSomethingName,
        field = model.Field{
          name = model.Name{"other"},
          term = model.Term{
            literal = model.Literal{
              string = "something else"}}}}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{
        variable = testTypes.testTypePersonOrSomethingName},
      argument = model.Type{literal = model.LiteralType{`string`}}}}
```

##### inject int into PersonOrSomething other variant

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypePersonOrSomethingName,
        field = model.Field{
          name = model.Name{"other"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{
        variable = testTypes.testTypePersonOrSomethingName},
      argument = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

#### Polymorphic recursive union injections

##### inject boolean into UnionPolymorphicRecursive

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeUnionPolymorphicRecursiveName,
        field = model.Field{
          name = model.Name{"bool"},
          term = model.Term{literal = model.Literal{boolean = true}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            variable = testTypes.testTypeUnionPolymorphicRecursiveName},
          argument = model.Type{
            variable = model.Name{"t0"}}}}}}
```

##### inject string value into UnionPolymorphicRecursive

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeUnionPolymorphicRecursiveName,
        field = model.Field{
          name = model.Name{"value"},
          term = model.Term{literal = model.Literal{string = "test"}}}}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{
        variable = testTypes.testTypeUnionPolymorphicRecursiveName},
      argument = model.Type{literal = model.LiteralType{`string`}}}}
```

##### inject int value into UnionPolymorphicRecursive

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeUnionPolymorphicRecursiveName,
        field = model.Field{
          name = model.Name{"value"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 123:int32}}}}}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{
        variable = testTypes.testTypeUnionPolymorphicRecursiveName},
      argument = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

#### Polymorphic unions from lambda

##### lambda creating PersonOrSomething other variant

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          inject = model.Injection{
            typeName = testTypes.testTypePersonOrSomethingName,
            field = model.Field{
              name = model.Name{"other"},
              term = model.Term{
                variable = model.Name{"x"}}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = testTypes.testTypePersonOrSomethingName},
              argument = model.Type{
                variable = model.Name{"t0"}}}}}}}}
```

##### lambda creating UnionPolymorphicRecursive value variant

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          inject = model.Injection{
            typeName = testTypes.testTypeUnionPolymorphicRecursiveName,
            field = model.Field{
              name = model.Name{"value"},
              term = model.Term{
                variable = model.Name{"x"}}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = testTypes.testTypeUnionPolymorphicRecursiveName},
              argument = model.Type{
                variable = model.Name{"t0"}}}}}}}}
```

#### Unions in complex contexts

##### union in tuple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (
          model.Term{
            inject = model.Injection{
              typeName = testTypes.testTypeNumberName,
              field = model.Field{
                name = model.Name{"int"},
                term = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}}},
          model.Term{literal = model.Literal{string = "context"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{variable = testTypes.testTypeNumberName},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

##### union in list

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [
        model.Term{
          inject = model.Injection{
            typeName = testTypes.testTypeNumberName,
            field = model.Field{
              name = model.Name{"int"},
              term = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 1:int32}}}}}},
        model.Term{
          inject = model.Injection{
            typeName = testTypes.testTypeNumberName,
            field = model.Field{
              name = model.Name{"float"},
              term = model.Term{
                literal = model.Literal{
                  float = model.FloatValue{
                    float32 = 2.5:float32}}}}}}]})
expected: print.model.type model.Type{list = model.Type{variable = testTypes.testTypeNumberName}}
```

##### polymorphic union in let binding

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"value"},
            term = model.Term{
              inject = model.Injection{
                typeName = testTypes.testTypePersonOrSomethingName,
                field = model.Field{
                  name = model.Name{"other"},
                  term = model.Term{
                    literal = model.Literal{
                      string = "test"}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"value"}}}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{
        variable = testTypes.testTypePersonOrSomethingName},
      argument = model.Type{literal = model.LiteralType{`string`}}}}
```

#### Multi-parameter polymorphic injections

##### either left with int

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeEitherName,
        field = model.Field{
          name = model.Name{"left"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = testTypes.testTypeEitherName},
              argument = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}},
          argument = model.Type{
            variable = model.Name{"t0"}}}}}}
```

##### either right with string

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeEitherName,
        field = model.Field{
          name = model.Name{"right"},
          term = model.Term{
            literal = model.Literal{
              string = "hello"}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = testTypes.testTypeEitherName},
              argument = model.Type{
                variable = model.Name{"t0"}}}},
          argument = model.Type{
            literal = model.LiteralType{
              `string`}}}}}}
```

##### either containing LatLonPoly in list

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeEitherName,
        field = model.Field{
          name = model.Name{"right"},
          term = model.Term{
            list = [
              model.Term{
                record = model.Record{
                  typeName = testTypes.testTypeLatLonPolyName,
                  fields = [
                    model.Field{
                      name = model.Name{"lat"},
                      term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 40:int32}}}},
                    model.Field{
                      name = model.Name{"lon"},
                      term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -74:int32}}}}]}}]}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = testTypes.testTypeEitherName},
              argument = model.Type{
                variable = model.Name{"t0"}}}},
          argument = model.Type{
            list = model.Type{
              application = model.ApplicationType{
                function = model.Type{
                  variable = testTypes.testTypeLatLonPolyName},
                argument = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}}}}}}}
```

##### either in triple in map with shared type variables

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x0"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x1"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x2"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  map = map{
                    model.Term{literal = model.Literal{string = "key"}} = model.Term{
                      record = model.Record{
                        typeName = testTypes.testTypeTripleName,
                        fields = [
                          model.Field{
                            name = model.Name{"first"},
                            term = model.Term{
                              inject = model.Injection{
                                typeName = testTypes.testTypeEitherName,
                                field = model.Field{
                                  name = model.Name{"left"},
                                  term = model.Term{
                                    variable = model.Name{"x0"}}}}}},
                          model.Field{
                            name = model.Name{"second"},
                            term = model.Term{
                              inject = model.Injection{
                                typeName = testTypes.testTypeEitherName,
                                field = model.Field{
                                  name = model.Name{"left"},
                                  term = model.Term{
                                    variable = model.Name{"x0"}}}}}},
                          model.Field{
                            name = model.Name{"third"},
                            term = model.Term{
                              inject = model.Injection{
                                typeName = testTypes.testTypeEitherName,
                                field = model.Field{
                                  name = model.Name{"right"},
                                  term = model.Term{
                                    variable = model.Name{"x1"}}}}}}]}}}}}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"t1"},
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"t2"},
              body = model.Type{
                forall = model.ForallType{
                  parameter = model.Name{"t3"},
                  body = model.Type{
                    forall = model.ForallType{
                      parameter = model.Name{"t4"},
                      body = model.Type{
                        forall = model.ForallType{
                          parameter = model.Name{"t5"},
                          body = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                variable = model.Name{"t0"}},
                              codomain = model.Type{
                                function = model.FunctionType{
                                  domain = model.Type{
                                    variable = model.Name{"t1"}},
                                  codomain = model.Type{
                                    function = model.FunctionType{
                                      domain = model.Type{
                                        variable = model.Name{"t2"}},
                                      codomain = model.Type{
                                        map = model.MapType{
                                          keys = model.Type{
                                            literal = model.LiteralType{
                                              `string`}},
                                          values = model.Type{
                                            application = model.ApplicationType{
                                              function = model.Type{
                                                application = model.ApplicationType{
                                                  function = model.Type{
                                                    application = model.ApplicationType{
                                                      function = model.Type{
                                                        variable = testTypes.testTypeTripleName},
                                                      argument = model.Type{
                                                        application = model.ApplicationType{
                                                          function = model.Type{
                                                            application = model.ApplicationType{
                                                              function = model.Type{
                                                                variable = testTypes.testTypeEitherName},
                                                              argument = model.Type{
                                                                variable = model.Name{"t0"}}}},
                                                          argument = model.Type{
                                                            variable = model.Name{"t3"}}}}}},
                                                  argument = model.Type{
                                                    application = model.ApplicationType{
                                                      function = model.Type{
                                                        application = model.ApplicationType{
                                                          function = model.Type{
                                                            variable = testTypes.testTypeEitherName},
                                                          argument = model.Type{
                                                            variable = model.Name{"t0"}}}},
                                                      argument = model.Type{
                                                        variable = model.Name{"t4"}}}}}},
                                              argument = model.Type{
                                                application = model.ApplicationType{
                                                  function = model.Type{
                                                    application = model.ApplicationType{
                                                      function = model.Type{
                                                        variable = testTypes.testTypeEitherName},
                                                      argument = model.Type{
                                                        variable = model.Name{"t5"}}}},
                                                  argument = model.Type{
                                                    variable = model.Name{"t1"}}}}}}}}}}}}}}}}}}}}}}}}}}
```

### Wrapped terms

#### Monomorphic wrapped terms

##### string alias

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      wrap = model.WrappedTerm{
        typeName = testTypes.testTypeStringAliasName,
        body = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.type model.Type{variable = testTypes.testTypeStringAliasName}
```

##### wrapped integer

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      wrap = model.WrappedTerm{
        typeName = testTypes.testTypeStringAliasName,
        body = model.Term{literal = model.Literal{string = "wrapped"}}}})
expected: print.model.type model.Type{variable = testTypes.testTypeStringAliasName}
```

##### wrapped in tuple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (
          model.Term{
            wrap = model.WrappedTerm{
              typeName = testTypes.testTypeStringAliasName,
              body = model.Term{literal = model.Literal{string = "first"}}}},
          model.Term{literal = model.Literal{string = "second"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{variable = testTypes.testTypeStringAliasName},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

#### Polymorphic wrapped terms

##### polymorphic wrapper with int

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      wrap = model.WrappedTerm{
        typeName = testTypes.testTypePolymorphicWrapperName,
        body = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{
        variable = testTypes.testTypePolymorphicWrapperName},
      argument = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

##### polymorphic wrapper with string

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      wrap = model.WrappedTerm{
        typeName = testTypes.testTypePolymorphicWrapperName,
        body = model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]}}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{
        variable = testTypes.testTypePolymorphicWrapperName},
      argument = model.Type{literal = model.LiteralType{`string`}}}}
```

##### polymorphic wrapper from lambda

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          wrap = model.WrappedTerm{
            typeName = testTypes.testTypePolymorphicWrapperName,
            body = model.Term{
              list = [model.Term{variable = model.Name{"x"}}]}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = testTypes.testTypePolymorphicWrapperName},
              argument = model.Type{
                variable = model.Name{"t0"}}}}}}}}
```

#### Wrapped terms in complex contexts

##### wrapped in record

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypePersonName,
        fields = [
          model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "John"}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Doe"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}})
expected: print.model.type model.Type{variable = testTypes.testTypePersonName}
```

##### wrapped in let binding

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"alias"},
            term = model.Term{
              wrap = model.WrappedTerm{
                typeName = testTypes.testTypeStringAliasName,
                body = model.Term{
                  literal = model.Literal{
                    string = "test"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"alias"}}}})
expected: print.model.type model.Type{variable = testTypes.testTypeStringAliasName}
```

##### wrapped in list

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [
        model.Term{
          wrap = model.WrappedTerm{
            typeName = testTypes.testTypeStringAliasName,
            body = model.Term{literal = model.Literal{string = "first"}}}},
        model.Term{
          wrap = model.WrappedTerm{
            typeName = testTypes.testTypeStringAliasName,
            body = model.Term{literal = model.Literal{string = "second"}}}}]})
expected: print.model.type model.Type{list = model.Type{variable = testTypes.testTypeStringAliasName}}
```

#### Nested wrapped terms

##### wrapped tuple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      wrap = model.WrappedTerm{
        typeName = testTypes.testTypePolymorphicWrapperName,
        body = model.Term{
          list = [
            model.Term{
              pair = (
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                  model.Term{literal = model.Literal{string = "a"}})⟨model.Term⟩⟨model.Term⟩}]}}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{
        variable = testTypes.testTypePolymorphicWrapperName},
      argument = model.Type{
        pair = model.PairType{
          first = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}},
          second = model.Type{
            literal = model.LiteralType{
              `string`}}}}}}
```

##### wrapped optional

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      wrap = model.WrappedTerm{
        typeName = testTypes.testTypePolymorphicWrapperName,
        body = model.Term{
          list = [model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}}]}}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{
        variable = testTypes.testTypePolymorphicWrapperName},
      argument = model.Type{
        optional = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}}
```

##### wrapped map

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      wrap = model.WrappedTerm{
        typeName = testTypes.testTypePolymorphicWrapperName,
        body = model.Term{
          list = [
            model.Term{
              map = map{
                model.Term{literal = model.Literal{string = "key"}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}}}]}}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{
        variable = testTypes.testTypePolymorphicWrapperName},
      argument = model.Type{
        map = model.MapType{
          keys = model.Type{
            literal = model.LiteralType{
              `string`}},
          values = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}}}
```

#### Multiple wrapping levels

##### wrapped in optional

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      optional = given model.Term{
          wrap = model.WrappedTerm{
            typeName = testTypes.testTypeStringAliasName,
            body = model.Term{
              literal = model.Literal{
                string = "wrapped"}}}}})
expected: print.model.type model.Type{optional = model.Type{variable = testTypes.testTypeStringAliasName}}
```

##### list of wrapped polymorphic

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [
        model.Term{
          wrap = model.WrappedTerm{
            typeName = testTypes.testTypePolymorphicWrapperName,
            body = model.Term{
              list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}},
        model.Term{
          wrap = model.WrappedTerm{
            typeName = testTypes.testTypePolymorphicWrapperName,
            body = model.Term{
              list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}}]})
expected: print.model.type
  model.Type{
    list = model.Type{
      application = model.ApplicationType{
        function = model.Type{
          variable = testTypes.testTypePolymorphicWrapperName},
        argument = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}}
```

#### Multi-parameter polymorphic wrappers

##### symmetric triple wrapping simple types

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      wrap = model.WrappedTerm{
        typeName = testTypes.testTypeSymmetricTripleName,
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeTripleName,
            fields = [
              model.Field{
                name = model.Name{"first"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
              model.Field{name = model.Name{"second"}, term = model.Term{literal = model.Literal{string = "edge"}}},
              model.Field{
                name = model.Name{"third"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}]}}}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            variable = testTypes.testTypeSymmetricTripleName},
          argument = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}},
      argument = model.Type{literal = model.LiteralType{`string`}}}}
```

##### symmetric triple from lambda

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"v1"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"e"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"v2"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = testTypes.testTypeSymmetricTripleName,
                    body = model.Term{
                      record = model.Record{
                        typeName = testTypes.testTypeTripleName,
                        fields = [
                          model.Field{name = model.Name{"first"}, term = model.Term{variable = model.Name{"v1"}}},
                          model.Field{name = model.Name{"second"}, term = model.Term{variable = model.Name{"e"}}},
                          model.Field{name = model.Name{"third"}, term = model.Term{variable = model.Name{"v2"}}}]}}}}}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"t1"},
          body = model.Type{
            function = model.FunctionType{
              domain = model.Type{
                variable = model.Name{"t0"}},
              codomain = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t1"}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        variable = model.Name{"t0"}},
                      codomain = model.Type{
                        application = model.ApplicationType{
                          function = model.Type{
                            application = model.ApplicationType{
                              function = model.Type{
                                variable = testTypes.testTypeSymmetricTripleName},
                              argument = model.Type{
                                variable = model.Name{"t0"}}}},
                          argument = model.Type{
                            variable = model.Name{"t1"}}}}}}}}}}}}}}
```

##### symmetric triple with nested polymorphic types and foldl

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"sumList"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"lst"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.lists.foldl"}},
                            argument = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"acc"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{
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
                                              variable = model.Name{"acc"}}}},
                                        argument = model.Term{
                                          variable = model.Name{"x"}}}}}}}}}},
                        argument = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 0:int32}}}}},
                    argument = model.Term{
                      variable = model.Name{"lst"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"nums1"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"nums2"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = testTypes.testTypeSymmetricTripleName,
                    body = model.Term{
                      record = model.Record{
                        typeName = testTypes.testTypeTripleName,
                        fields = [
                          model.Field{
                            name = model.Name{"first"},
                            term = model.Term{
                              application = model.Application{
                                function = model.Term{variable = model.Name{"sumList"}},
                                argument = model.Term{variable = model.Name{"nums1"}}}}},
                          model.Field{
                            name = model.Name{"second"},
                            term = model.Term{
                              list = [model.Term{variable = model.Name{"nums1"}}, model.Term{variable = model.Name{"nums2"}}]}},
                          model.Field{
                            name = model.Name{"third"},
                            term = model.Term{
                              application = model.Application{
                                function = model.Term{variable = model.Name{"sumList"}},
                                argument = model.Term{variable = model.Name{"nums2"}}}}}]}}}}}}}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        list = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}},
      codomain = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            list = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}},
          codomain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                application = model.ApplicationType{
                  function = model.Type{
                    variable = testTypes.testTypeSymmetricTripleName},
                  argument = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              argument = model.Type{
                list = model.Type{
                  list = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}}}}}}}
```

### Eliminations

#### Record eliminations

##### Simple record projections

###### project firstName from Person

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{project = model.Projection{typeName = testTypes.testTypePersonName, fieldName = model.Name{"firstName"}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = model.Name{"Person"}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

###### project lastName from Person

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{project = model.Projection{typeName = testTypes.testTypePersonName, fieldName = model.Name{"lastName"}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = model.Name{"Person"}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

###### project age from Person

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{project = model.Projection{typeName = testTypes.testTypePersonName, fieldName = model.Name{"age"}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = model.Name{"Person"}},
      codomain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

###### project lat from LatLon

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{project = model.Projection{typeName = testTypes.testTypeLatLonName, fieldName = model.Name{"lat"}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = model.Name{"LatLon"}},
      codomain = model.Type{
        literal = model.LiteralType{
          float = model.FloatType{
            `float32`}}}}}
```

###### project lon from LatLon

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{project = model.Projection{typeName = testTypes.testTypeLatLonName, fieldName = model.Name{"lon"}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = model.Name{"LatLon"}},
      codomain = model.Type{
        literal = model.LiteralType{
          float = model.FloatType{
            `float32`}}}}}
```

##### Record projections applied to records

###### project firstName applied to person record

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          project = model.Projection{
            typeName = testTypes.testTypePersonName,
            fieldName = model.Name{"firstName"}}},
        argument = model.Term{
          record = model.Record{
            typeName = model.Name{"Person"},
            fields = [
              model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
              model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

###### project age applied to person record

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          project = model.Projection{
            typeName = testTypes.testTypePersonName,
            fieldName = model.Name{"age"}}},
        argument = model.Term{
          record = model.Record{
            typeName = model.Name{"Person"},
            fields = [
              model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Bob"}}},
              model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Jones"}}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 25:int32}}}}]}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

###### project lat applied to LatLon record

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          project = model.Projection{
            typeName = testTypes.testTypeLatLonName,
            fieldName = model.Name{"lat"}}},
        argument = model.Term{
          record = model.Record{
            typeName = model.Name{"LatLon"},
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 40.7128:float32}}}},
              model.Field{
                name = model.Name{"lon"},
                term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = -74.006:float32}}}}]}}}})
expected: print.model.type model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
```

##### Polymorphic record projections

###### project lat from polymorphic LatLonPoly

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{project = model.Projection{typeName = testTypes.testTypeLatLonPolyName, fieldName = model.Name{"lat"}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = model.Name{"LatLonPoly"}},
              argument = model.Type{
                variable = model.Name{"t0"}}}},
          codomain = model.Type{
            variable = model.Name{"t0"}}}}}}
```

###### project lon from polymorphic LatLonPoly

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{project = model.Projection{typeName = testTypes.testTypeLatLonPolyName, fieldName = model.Name{"lon"}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = model.Name{"LatLonPoly"}},
              argument = model.Type{
                variable = model.Name{"t0"}}}},
          codomain = model.Type{
            variable = model.Name{"t0"}}}}}}
```

###### project head from BuddyListA

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{project = model.Projection{typeName = testTypes.testTypeBuddyListAName, fieldName = model.Name{"head"}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = model.Name{"BuddyListA"}},
              argument = model.Type{
                variable = model.Name{"t0"}}}},
          codomain = model.Type{
            variable = model.Name{"t0"}}}}}}
```

###### project tail from BuddyListA

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{project = model.Projection{typeName = testTypes.testTypeBuddyListAName, fieldName = model.Name{"tail"}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = model.Name{"BuddyListA"}},
              argument = model.Type{
                variable = model.Name{"t0"}}}},
          codomain = model.Type{
            optional = model.Type{
              application = model.ApplicationType{
                function = model.Type{
                  variable = model.Name{"BuddyListB"}},
                argument = model.Type{
                  variable = model.Name{"t0"}}}}}}}}}
```

##### Polymorphic record projections applied

###### project lat from LatLonPoly with int32

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          project = model.Projection{
            typeName = testTypes.testTypeLatLonPolyName,
            fieldName = model.Name{"lat"}}},
        argument = model.Term{
          record = model.Record{
            typeName = model.Name{"LatLonPoly"},
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 40:int32}}}},
              model.Field{
                name = model.Name{"lon"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -74:int32}}}}]}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

###### project lon from LatLonPoly with float64

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          project = model.Projection{
            typeName = testTypes.testTypeLatLonPolyName,
            fieldName = model.Name{"lon"}}},
        argument = model.Term{
          record = model.Record{
            typeName = model.Name{"LatLonPoly"},
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 40.7128:float64}}}},
              model.Field{
                name = model.Name{"lon"},
                term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = -74.006:float64}}}}]}}}})
expected: print.model.type model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
```

###### project head from BuddyListA with string

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          project = model.Projection{
            typeName = testTypes.testTypeBuddyListAName,
            fieldName = model.Name{"head"}}},
        argument = model.Term{
          record = model.Record{
            typeName = model.Name{"BuddyListA"},
            fields = [
              model.Field{name = model.Name{"head"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
              model.Field{name = model.Name{"tail"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

##### Record projections with variables

###### project from lambda parameter

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"person"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              project = model.Projection{
                typeName = testTypes.testTypePersonName,
                fieldName = model.Name{"firstName"}}},
            argument = model.Term{
              variable = model.Name{"person"}}}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = model.Name{"Person"}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

###### project from polymorphic lambda parameter

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"coords"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              project = model.Projection{
                typeName = testTypes.testTypeLatLonPolyName,
                fieldName = model.Name{"lat"}}},
            argument = model.Term{
              variable = model.Name{"coords"}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = model.Name{"LatLonPoly"}},
              argument = model.Type{
                variable = model.Name{"t0"}}}},
          codomain = model.Type{
            variable = model.Name{"t0"}}}}}}
```

###### multiple projections from same record

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"person"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          pair = (
              model.Term{
                application = model.Application{
                  function = model.Term{
                    project = model.Projection{
                      typeName = testTypes.testTypePersonName,
                      fieldName = model.Name{"firstName"}}},
                  argument = model.Term{variable = model.Name{"person"}}}},
              model.Term{
                application = model.Application{
                  function = model.Term{
                    project = model.Projection{
                      typeName = testTypes.testTypePersonName,
                      fieldName = model.Name{"lastName"}}},
                  argument = model.Term{variable = model.Name{"person"}}}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = model.Name{"Person"}},
      codomain = model.Type{
        pair = model.PairType{
          first = model.Type{
            literal = model.LiteralType{
              `string`}},
          second = model.Type{
            literal = model.LiteralType{
              `string`}}}}}}
```

##### Record projections in complex contexts

###### projection in let binding

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"person"},
            term = model.Term{
              record = model.Record{
                typeName = model.Name{"Person"},
                fields = [
                  model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Charlie"}}},
                  model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Brown"}}},
                  model.Field{
                    name = model.Name{"age"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 35:int32}}}}]}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"getName"},
            term = model.Term{
              project = model.Projection{
                typeName = testTypes.testTypePersonName,
                fieldName = model.Name{"firstName"}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"getName"}},
            argument = model.Term{
              variable = model.Name{"person"}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

###### projection in tuple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (
          model.Term{project = model.Projection{typeName = testTypes.testTypePersonName, fieldName = model.Name{"firstName"}}},
          model.Term{project = model.Projection{typeName = testTypes.testTypePersonName, fieldName = model.Name{"age"}}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"Person"}},
          codomain = model.Type{
            literal = model.LiteralType{
              `string`}}}},
      second = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"Person"}},
          codomain = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}}}
```

###### projection in list

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [
        model.Term{project = model.Projection{typeName = testTypes.testTypePersonName, fieldName = model.Name{"firstName"}}},
        model.Term{project = model.Projection{typeName = testTypes.testTypePersonName, fieldName = model.Name{"lastName"}}}]})
expected: print.model.type
  model.Type{
    list = model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"Person"}},
        codomain = model.Type{
          literal = model.LiteralType{
            `string`}}}}}
```

##### Multi-parameter polymorphic projections

###### project first from Triple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{project = model.Projection{typeName = testTypes.testTypeTripleName, fieldName = model.Name{"first"}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"t1"},
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"t2"},
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        application = model.ApplicationType{
                          function = model.Type{
                            application = model.ApplicationType{
                              function = model.Type{
                                variable = testTypes.testTypeTripleName},
                              argument = model.Type{
                                variable = model.Name{"t0"}}}},
                          argument = model.Type{
                            variable = model.Name{"t1"}}}},
                      argument = model.Type{
                        variable = model.Name{"t2"}}}},
                  codomain = model.Type{
                    variable = model.Name{"t0"}}}}}}}}}}
```

###### project second from Triple applied

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          project = model.Projection{
            typeName = testTypes.testTypeTripleName,
            fieldName = model.Name{"second"}}},
        argument = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeTripleName,
            fields = [
              model.Field{
                name = model.Name{"first"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
              model.Field{name = model.Name{"second"}, term = model.Term{literal = model.Literal{string = "middle"}}},
              model.Field{name = model.Name{"third"}, term = model.Term{literal = model.Literal{boolean = true}}}]}}}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

###### project from Triple and use second field, which is another polymorphic record

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"triple"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"key"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  cases = model.CaseStatement{
                    typeName = testTypes.testTypePersonOrSomethingName,
                    default = none⟨model.Term⟩,
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"person"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"p"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{optional = none⟨model.Term⟩}}}},
                      model.CaseAlternative{
                        name = model.Name{"other"},
                        handler = model.Term{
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
                                      variable = model.Name{"key"}}}},
                                argument = model.Term{
                                  variable = model.Name{"m"}}}}}}}]}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      project = model.Projection{
                        typeName = testTypes.testTypeTripleName,
                        fieldName = model.Name{"second"}}},
                    argument = model.Term{
                      variable = model.Name{"triple"}}}}}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"t1"},
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"t2"},
              body = model.Type{
                forall = model.ForallType{
                  parameter = model.Name{"t3"},
                  body = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        application = model.ApplicationType{
                          function = model.Type{
                            application = model.ApplicationType{
                              function = model.Type{
                                application = model.ApplicationType{
                                  function = model.Type{
                                    variable = testTypes.testTypeTripleName},
                                  argument = model.Type{
                                    variable = model.Name{"t0"}}}},
                              argument = model.Type{
                                application = model.ApplicationType{
                                  function = model.Type{
                                    variable = testTypes.testTypePersonOrSomethingName},
                                  argument = model.Type{
                                    map = model.MapType{
                                      keys = model.Type{
                                        variable = model.Name{"t1"}},
                                      values = model.Type{
                                        variable = model.Name{"t2"}}}}}}}},
                          argument = model.Type{
                            variable = model.Name{"t3"}}}},
                      codomain = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            variable = model.Name{"t1"}},
                          codomain = model.Type{
                            optional = model.Type{
                              variable = model.Name{"t2"}}}}}}}}}}}}}}}
```

##### Higher-order record projections

###### map projection over list of records

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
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
              variable = model.Name{"hydra.core.lib.lists.map"}},
            argument = model.Term{
              project = model.Projection{
                typeName = testTypes.testTypePersonName,
                fieldName = model.Name{"firstName"}}}}},
        argument = model.Term{
          list = [
            model.Term{
              record = model.Record{
                typeName = testTypes.testTypePersonName,
                fields = [
                  model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
                  model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
                  model.Field{
                    name = model.Name{"age"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}},
            model.Term{
              record = model.Record{
                typeName = testTypes.testTypePersonName,
                fields = [
                  model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Bob"}}},
                  model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Jones"}}},
                  model.Field{
                    name = model.Name{"age"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 25:int32}}}}]}}]}}})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
```

###### map polymorphic projection

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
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
              variable = model.Name{"hydra.core.lib.lists.map"}},
            argument = model.Term{
              project = model.Projection{
                typeName = testTypes.testTypeLatLonPolyName,
                fieldName = model.Name{"lat"}}}}},
        argument = model.Term{
          list = [
            model.Term{
              record = model.Record{
                typeName = testTypes.testTypeLatLonPolyName,
                fields = [
                  model.Field{
                    name = model.Name{"lat"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 40:int32}}}},
                  model.Field{
                    name = model.Name{"lon"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -74:int32}}}}]}},
            model.Term{
              record = model.Record{
                typeName = testTypes.testTypeLatLonPolyName,
                fields = [
                  model.Field{
                    name = model.Name{"lat"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 34:int32}}}},
                  model.Field{
                    name = model.Name{"lon"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -118:int32}}}}]}}]}}})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

###### filter using projection

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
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
              variable = model.Name{"hydra.core.lib.lists.filter"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"person"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.ordering.gt"}},
                        argument = model.Term{
                          application = model.Application{
                            function = model.Term{
                              project = model.Projection{
                                typeName = testTypes.testTypePersonName,
                                fieldName = model.Name{"age"}}},
                            argument = model.Term{
                              variable = model.Name{"person"}}}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 30:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{
              record = model.Record{
                typeName = testTypes.testTypePersonName,
                fields = [
                  model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
                  model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
                  model.Field{
                    name = model.Name{"age"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 35:int32}}}}]}},
            model.Term{
              record = model.Record{
                typeName = testTypes.testTypePersonName,
                fields = [
                  model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Bob"}}},
                  model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Jones"}}},
                  model.Field{
                    name = model.Name{"age"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 25:int32}}}}]}}]}}})
expected: print.model.type model.Type{list = model.Type{variable = testTypes.testTypePersonName}}
```

##### Recursive record projections

###### nested projection from recursive record

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"intList"},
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
                      application = model.Application{
                        function = model.Term{
                          project = model.Projection{
                            typeName = testTypes.testTypeIntListName,
                            fieldName = model.Name{"tail"}}},
                        argument = model.Term{
                          variable = model.Name{"intList"}}}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 0:int32}}}}},
            argument = model.Term{
              project = model.Projection{
                typeName = testTypes.testTypeIntListName,
                fieldName = model.Name{"head"}}}}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeIntListName},
      codomain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

##### Record projections with mutual recursion

###### project head from BuddyListA

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{project = model.Projection{typeName = testTypes.testTypeBuddyListAName, fieldName = model.Name{"head"}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = testTypes.testTypeBuddyListAName},
              argument = model.Type{
                variable = model.Name{"t0"}}}},
          codomain = model.Type{
            variable = model.Name{"t0"}}}}}}
```

###### project tail from BuddyListB

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{project = model.Projection{typeName = testTypes.testTypeBuddyListBName, fieldName = model.Name{"tail"}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = testTypes.testTypeBuddyListBName},
              argument = model.Type{
                variable = model.Name{"t0"}}}},
          codomain = model.Type{
            optional = model.Type{
              application = model.ApplicationType{
                function = model.Type{
                  variable = testTypes.testTypeBuddyListAName},
                argument = model.Type{
                  variable = model.Name{"t0"}}}}}}}}}
```

###### chained projections across mutual recursion

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"listA"},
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
                      application = model.Application{
                        function = model.Term{
                          project = model.Projection{
                            typeName = testTypes.testTypeBuddyListAName,
                            fieldName = model.Name{"tail"}}},
                        argument = model.Term{
                          variable = model.Name{"listA"}}}}}},
                argument = model.Term{
                  optional = none⟨model.Term⟩}}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"listB"},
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
                              application = model.Application{
                                function = model.Term{
                                  project = model.Projection{
                                    typeName = testTypes.testTypeBuddyListBName,
                                    fieldName = model.Name{"tail"}}},
                                argument = model.Term{
                                  variable = model.Name{"listB"}}}}}},
                        argument = model.Term{
                          optional = none⟨model.Term⟩}}},
                    argument = model.Term{
                      project = model.Projection{
                        typeName = testTypes.testTypeBuddyListAName,
                        fieldName = model.Name{"tail"}}}}}}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = testTypes.testTypeBuddyListAName},
              argument = model.Type{
                variable = model.Name{"t0"}}}},
          codomain = model.Type{
            optional = model.Type{
              application = model.ApplicationType{
                function = model.Type{
                  variable = testTypes.testTypeBuddyListBName},
                argument = model.Type{
                  variable = model.Name{"t0"}}}}}}}}}
```

##### Projections with variables

###### project from lambda parameter

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"person"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              project = model.Projection{
                typeName = testTypes.testTypePersonName,
                fieldName = model.Name{"firstName"}}},
            argument = model.Term{
              variable = model.Name{"person"}}}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = model.Name{"Person"}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

###### project from polymorphic lambda parameter

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"coords"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              project = model.Projection{
                typeName = testTypes.testTypeLatLonPolyName,
                fieldName = model.Name{"lat"}}},
            argument = model.Term{
              variable = model.Name{"coords"}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = model.Name{"LatLonPoly"}},
              argument = model.Type{
                variable = model.Name{"t0"}}}},
          codomain = model.Type{
            variable = model.Name{"t0"}}}}}}
```

###### multiple projections from same record

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"person"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          pair = (
              model.Term{
                application = model.Application{
                  function = model.Term{
                    project = model.Projection{
                      typeName = testTypes.testTypePersonName,
                      fieldName = model.Name{"firstName"}}},
                  argument = model.Term{variable = model.Name{"person"}}}},
              model.Term{
                application = model.Application{
                  function = model.Term{
                    project = model.Projection{
                      typeName = testTypes.testTypePersonName,
                      fieldName = model.Name{"lastName"}}},
                  argument = model.Term{variable = model.Name{"person"}}}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = model.Name{"Person"}},
      codomain = model.Type{
        pair = model.PairType{
          first = model.Type{
            literal = model.LiteralType{
              `string`}},
          second = model.Type{
            literal = model.LiteralType{
              `string`}}}}}}
```

#### Union eliminations

##### Simple unit inject eliminations

###### match Comparison with all cases

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      cases = model.CaseStatement{
        typeName = testTypes.testTypeComparisonName,
        default = none⟨model.Term⟩,
        cases = [
          model.CaseAlternative{
            name = model.Name{"lessThan"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    string = "less"}}}}},
          model.CaseAlternative{
            name = model.Name{"equalTo"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    string = "equal"}}}}},
          model.CaseAlternative{
            name = model.Name{"greaterThan"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    string = "greater"}}}}}]}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeComparisonName},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

###### match Comparison returning int32

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      cases = model.CaseStatement{
        typeName = testTypes.testTypeComparisonName,
        default = none⟨model.Term⟩,
        cases = [
          model.CaseAlternative{
            name = model.Name{"lessThan"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = -1:int32}}}}}},
          model.CaseAlternative{
            name = model.Name{"equalTo"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 0:int32}}}}}},
          model.CaseAlternative{
            name = model.Name{"greaterThan"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}}}}}]}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeComparisonName},
      codomain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

###### match applied to Comparison variant

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          cases = model.CaseStatement{
            typeName = testTypes.testTypeComparisonName,
            default = none⟨model.Term⟩,
            cases = [
              model.CaseAlternative{
                name = model.Name{"lessThan"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        string = "less"}}}}},
              model.CaseAlternative{
                name = model.Name{"equalTo"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        string = "equal"}}}}},
              model.CaseAlternative{
                name = model.Name{"greaterThan"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        string = "greater"}}}}}]}},
        argument = model.Term{
          inject = model.Injection{
            typeName = testTypes.testTypeComparisonName,
            field = model.Field{
              name = model.Name{"equalTo"},
              term = model.Term{
                `unit`}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

##### Union eliminations with data

###### match Number extracting int values

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      cases = model.CaseStatement{
        typeName = testTypes.testTypeNumberName,
        default = none⟨model.Term⟩,
        cases = [
          model.CaseAlternative{
            name = model.Name{"int"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"i"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"i"}}}}},
          model.CaseAlternative{
            name = model.Name{"float"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"f"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 0:int32}}}}}}]}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeNumberName},
      codomain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

###### match Number converting to string

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      cases = model.CaseStatement{
        typeName = testTypes.testTypeNumberName,
        default = none⟨model.Term⟩,
        cases = [
          model.CaseAlternative{
            name = model.Name{"int"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"i"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.literals.printInt32"}},
                    argument = model.Term{
                      variable = model.Name{"i"}}}}}}},
          model.CaseAlternative{
            name = model.Name{"float"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"f"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.literals.printFloat32"}},
                    argument = model.Term{
                      variable = model.Name{"f"}}}}}}}]}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeNumberName},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

###### match Number applied to int variant

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          cases = model.CaseStatement{
            typeName = testTypes.testTypeNumberName,
            default = none⟨model.Term⟩,
            cases = [
              model.CaseAlternative{
                name = model.Name{"int"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"i"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.math.add"}},
                            argument = model.Term{
                              variable = model.Name{"i"}}}},
                        argument = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 10:int32}}}}}}}},
              model.CaseAlternative{
                name = model.Name{"float"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"f"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 0:int32}}}}}}]}},
        argument = model.Term{
          inject = model.Injection{
            typeName = testTypes.testTypeNumberName,
            field = model.Field{
              name = model.Name{"int"},
              term = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 42:int32}}}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

###### match Timestamp with mixed data types

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      cases = model.CaseStatement{
        typeName = testTypes.testTypeTimestampName,
        default = none⟨model.Term⟩,
        cases = [
          model.CaseAlternative{
            name = model.Name{"unixTimeMillis"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"millis"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.literals.printUint64"}},
                    argument = model.Term{
                      variable = model.Name{"millis"}}}}}}},
          model.CaseAlternative{
            name = model.Name{"date"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"dateStr"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"dateStr"}}}}}]}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeTimestampName},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

##### Polymorphic union eliminations

###### Simple polymorphic unions

####### match PersonOrSomething with string

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      cases = model.CaseStatement{
        typeName = testTypes.testTypePersonOrSomethingName,
        default = none⟨model.Term⟩,
        cases = [
          model.CaseAlternative{
            name = model.Name{"person"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"p"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      project = model.Projection{
                        typeName = testTypes.testTypePersonName,
                        fieldName = model.Name{"firstName"}}},
                    argument = model.Term{
                      variable = model.Name{"p"}}}}}}},
          model.CaseAlternative{
            name = model.Name{"other"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}}}]}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            variable = testTypes.testTypePersonOrSomethingName},
          argument = model.Type{
            literal = model.LiteralType{
              `string`}}}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

####### match PersonOrSomething instantiated with string

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          cases = model.CaseStatement{
            typeName = testTypes.testTypePersonOrSomethingName,
            default = none⟨model.Term⟩,
            cases = [
              model.CaseAlternative{
                name = model.Name{"person"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"p"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          project = model.Projection{
                            typeName = testTypes.testTypePersonName,
                            fieldName = model.Name{"firstName"}}},
                        argument = model.Term{
                          variable = model.Name{"p"}}}}}}},
              model.CaseAlternative{
                name = model.Name{"other"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{variable = model.Name{"x"}}}}}]}},
        argument = model.Term{
          inject = model.Injection{
            typeName = testTypes.testTypePersonOrSomethingName,
            field = model.Field{
              name = model.Name{"other"},
              term = model.Term{
                literal = model.Literal{
                  string = "test"}}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

###### using UnionPolymorphicRecursive

####### non-applied UnionPolymorphicRecursive

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"test"},
            term = model.Term{
              cases = model.CaseStatement{
                typeName = testTypes.testTypeUnionPolymorphicRecursiveName,
                default = given model.Term{
                    literal = model.Literal{
                      string = "other"}},
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"value"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"i"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.literals.printInt32"}},
                            argument = model.Term{
                              variable = model.Name{"i"}}}}}}}]}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"test"}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            variable = testTypes.testTypeUnionPolymorphicRecursiveName},
          argument = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

####### applied UnionPolymorphicRecursive with int32

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"test"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  cases = model.CaseStatement{
                    typeName = testTypes.testTypeUnionPolymorphicRecursiveName,
                    default = given model.Term{
                        literal = model.Literal{
                          string = "other"}},
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"value"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"i"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.literals.printInt32"}},
                                argument = model.Term{
                                  variable = model.Name{"i"}}}}}}}]}},
                argument = model.Term{
                  inject = model.Injection{
                    typeName = testTypes.testTypeUnionPolymorphicRecursiveName,
                    field = model.Field{
                      name = model.Name{"value"},
                      term = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 42:int32}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"test"}}}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

####### applied UnionPolymorphicRecursive with int32 in lambda

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"test"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      cases = model.CaseStatement{
                        typeName = testTypes.testTypeUnionPolymorphicRecursiveName,
                        default = given model.Term{
                            literal = model.Literal{
                              string = "other"}},
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"value"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"i"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.literals.printInt32"}},
                                    argument = model.Term{
                                      variable = model.Name{"i"}}}}}}}]}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"test"}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            variable = testTypes.testTypeUnionPolymorphicRecursiveName},
          argument = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

####### applied generic UnionPolymorphicRecursive in lambda

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"test"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      cases = model.CaseStatement{
                        typeName = testTypes.testTypeUnionPolymorphicRecursiveName,
                        default = given model.Term{
                            literal = model.Literal{
                              string = "other"}},
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"value"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"ignored"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{
                                  literal = model.Literal{
                                    string = "foo"}}}}}]}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"test"}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = testTypes.testTypeUnionPolymorphicRecursiveName},
              argument = model.Type{
                variable = model.Name{"t0"}}}},
          codomain = model.Type{
            literal = model.LiteralType{
              `string`}}}}}}
```

###### Using kernel types

####### case statement on CoderDirection applied to argument

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"dir"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"coder"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  cases = model.CaseStatement{
                    typeName = model.Name{"hydra.core.coders.CoderDirection"},
                    default = none⟨model.Term⟩,
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"encode"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"_"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"v12"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      application = model.Application{
                                        function = model.Term{
                                          project = model.Projection{
                                            typeName = model.Name{"hydra.core.coders.Coder"},
                                            fieldName = model.Name{"encode"}}},
                                        argument = model.Term{
                                          variable = model.Name{"coder"}}}},
                                    argument = model.Term{
                                      variable = model.Name{"v12"}}}}}}}}},
                      model.CaseAlternative{
                        name = model.Name{"decode"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"_"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"v12"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      application = model.Application{
                                        function = model.Term{
                                          project = model.Projection{
                                            typeName = model.Name{"hydra.core.coders.Coder"},
                                            fieldName = model.Name{"decode"}}},
                                        argument = model.Term{
                                          variable = model.Name{"coder"}}}},
                                    argument = model.Term{
                                      variable = model.Name{"v12"}}}}}}}}}]}},
                argument = model.Term{
                  variable = model.Name{"dir"}}}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"t1"},
          body = model.Type{
            function = model.FunctionType{
              domain = model.Type{
                variable = model.Name{"hydra.core.coders.CoderDirection"}},
              codomain = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        application = model.ApplicationType{
                          function = model.Type{
                            application = model.ApplicationType{
                              function = model.Type{
                                variable = model.Name{"hydra.core.coders.Coder"}},
                              argument = model.Type{
                                variable = model.Name{"t0"}}}},
                          argument = model.Type{
                            variable = model.Name{"t0"}}}},
                      argument = model.Type{
                        variable = model.Name{"t1"}}}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        variable = model.Name{"t0"}},
                      codomain = model.Type{
                        either = model.EitherType{
                          left = model.Type{
                            variable = model.Name{"t1"}},
                          right = model.Type{
                            variable = model.Name{"t0"}}}}}}}}}}}}}}
```

##### Union eliminations with defaults

###### match Comparison with default case

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      cases = model.CaseStatement{
        typeName = testTypes.testTypeComparisonName,
        default = given model.Term{literal = model.Literal{string = "unknown"}},
        cases = [
          model.CaseAlternative{
            name = model.Name{"lessThan"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    string = "less"}}}}},
          model.CaseAlternative{
            name = model.Name{"equalTo"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    string = "equal"}}}}}]}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeComparisonName},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

###### match Number with default case

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      cases = model.CaseStatement{
        typeName = testTypes.testTypeNumberName,
        default = given model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = -1:int32}}},
        cases = [
          model.CaseAlternative{
            name = model.Name{"int"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"i"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"i"}}}}}]}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeNumberName},
      codomain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

###### match UnionMonomorphic with default

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      cases = model.CaseStatement{
        typeName = testTypes.testTypeUnionMonomorphicName,
        default = given model.Term{literal = model.Literal{string = "fallback"}},
        cases = [
          model.CaseAlternative{
            name = model.Name{"bool"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"b"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.literals.printBoolean"}},
                    argument = model.Term{
                      variable = model.Name{"b"}}}}}}},
          model.CaseAlternative{
            name = model.Name{"string"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"s"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"s"}}}}}]}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeUnionMonomorphicName},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

##### Nested union eliminations

###### nested match statements

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      cases = model.CaseStatement{
        typeName = testTypes.testTypePersonOrSomethingName,
        default = none⟨model.Term⟩,
        cases = [
          model.CaseAlternative{
            name = model.Name{"person"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"p"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      project = model.Projection{
                        typeName = testTypes.testTypePersonName,
                        fieldName = model.Name{"firstName"}}},
                    argument = model.Term{
                      variable = model.Name{"p"}}}}}}},
          model.CaseAlternative{
            name = model.Name{"other"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      cases = model.CaseStatement{
                        typeName = testTypes.testTypeNumberName,
                        default = none⟨model.Term⟩,
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"int"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"i"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.literals.printInt32"}},
                                    argument = model.Term{
                                      variable = model.Name{"i"}}}}}}},
                          model.CaseAlternative{
                            name = model.Name{"float"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"f"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.literals.printFloat32"}},
                                    argument = model.Term{
                                      variable = model.Name{"f"}}}}}}}]}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}}}]}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            variable = testTypes.testTypePersonOrSomethingName},
          argument = model.Type{
            variable = testTypes.testTypeNumberName}}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

###### match in tuple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (
          model.Term{
            cases = model.CaseStatement{
              typeName = testTypes.testTypeComparisonName,
              default = none⟨model.Term⟩,
              cases = [
                model.CaseAlternative{
                  name = model.Name{"lessThan"},
                  handler = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 1:int32}}}}}},
                model.CaseAlternative{
                  name = model.Name{"equalTo"},
                  handler = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 0:int32}}}}}},
                model.CaseAlternative{
                  name = model.Name{"greaterThan"},
                  handler = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = -1:int32}}}}}}]}},
          model.Term{literal = model.Literal{string = "context"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = testTypes.testTypeComparisonName},
          codomain = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

##### Union eliminations in complex contexts

###### match in let binding

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"matcher"},
            term = model.Term{
              cases = model.CaseStatement{
                typeName = testTypes.testTypeComparisonName,
                default = none⟨model.Term⟩,
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"lessThan"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          literal = model.Literal{
                            string = "less"}}}}},
                  model.CaseAlternative{
                    name = model.Name{"equalTo"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          literal = model.Literal{
                            string = "equal"}}}}},
                  model.CaseAlternative{
                    name = model.Name{"greaterThan"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          literal = model.Literal{
                            string = "greater"}}}}}]}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"matcher"}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeComparisonName},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

###### match in record

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypePersonName,
        fields = [
          model.Field{
            name = model.Name{"firstName"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  cases = model.CaseStatement{
                    typeName = testTypes.testTypePersonOrSomethingName,
                    default = none⟨model.Term⟩,
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"person"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"p"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  project = model.Projection{
                                    typeName = testTypes.testTypePersonName,
                                    fieldName = model.Name{"firstName"}}},
                                argument = model.Term{
                                  variable = model.Name{"p"}}}}}}},
                      model.CaseAlternative{
                        name = model.Name{"other"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"x"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{variable = model.Name{"x"}}}}}]}},
                argument = model.Term{
                  inject = model.Injection{
                    typeName = testTypes.testTypePersonOrSomethingName,
                    field = model.Field{
                      name = model.Name{"other"},
                      term = model.Term{
                        literal = model.Literal{
                          string = "John"}}}}}}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Doe"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}})
expected: print.model.type model.Type{variable = testTypes.testTypePersonName}
```

###### match with polymorphic result in list

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [
        model.Term{
          application = model.Application{
            function = model.Term{
              cases = model.CaseStatement{
                typeName = testTypes.testTypePersonOrSomethingName,
                default = none⟨model.Term⟩,
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"person"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"p"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              project = model.Projection{
                                typeName = testTypes.testTypePersonName,
                                fieldName = model.Name{"age"}}},
                            argument = model.Term{
                              variable = model.Name{"p"}}}}}}},
                  model.CaseAlternative{
                    name = model.Name{"other"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{variable = model.Name{"x"}}}}}]}},
            argument = model.Term{
              inject = model.Injection{
                typeName = testTypes.testTypePersonOrSomethingName,
                field = model.Field{
                  name = model.Name{"other"},
                  term = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 25:int32}}}}}}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}]})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

##### Multi-parameter polymorphic case statements

###### case Either converting both to string

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      cases = model.CaseStatement{
        typeName = testTypes.testTypeEitherName,
        default = none⟨model.Term⟩,
        cases = [
          model.CaseAlternative{
            name = model.Name{"left"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.literals.printInt32"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}}},
          model.CaseAlternative{
            name = model.Name{"right"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.literals.printFloat32"}},
                    argument = model.Term{
                      variable = model.Name{"y"}}}}}}}]}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = testTypes.testTypeEitherName},
              argument = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}},
          argument = model.Type{
            literal = model.LiteralType{
              float = model.FloatType{
                `float32`}}}}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

###### case Either applied to injection

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          cases = model.CaseStatement{
            typeName = testTypes.testTypeEitherName,
            default = none⟨model.Term⟩,
            cases = [
              model.CaseAlternative{
                name = model.Name{"left"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"n"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.math.add"}},
                            argument = model.Term{
                              variable = model.Name{"n"}}}},
                        argument = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 1:int32}}}}}}}},
              model.CaseAlternative{
                name = model.Name{"right"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"s"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.strings.length"}},
                        argument = model.Term{
                          variable = model.Name{"s"}}}}}}}]}},
        argument = model.Term{
          inject = model.Injection{
            typeName = testTypes.testTypeEitherName,
            field = model.Field{
              name = model.Name{"left"},
              term = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 42:int32}}}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

###### case Either with Triple and nested projections

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"triple"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              cases = model.CaseStatement{
                typeName = testTypes.testTypeEitherName,
                default = none⟨model.Term⟩,
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"left"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"coords"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              project = model.Projection{
                                typeName = testTypes.testTypeLatLonPolyName,
                                fieldName = model.Name{"lat"}}},
                            argument = model.Term{
                              variable = model.Name{"coords"}}}}}}},
                  model.CaseAlternative{
                    name = model.Name{"right"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"t"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              project = model.Projection{
                                typeName = testTypes.testTypeTripleName,
                                fieldName = model.Name{"first"}}},
                            argument = model.Term{
                              variable = model.Name{"t"}}}}}}}]}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  project = model.Projection{
                    typeName = testTypes.testTypeTripleName,
                    fieldName = model.Name{"second"}}},
                argument = model.Term{
                  variable = model.Name{"triple"}}}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"t1"},
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"t2"},
              body = model.Type{
                forall = model.ForallType{
                  parameter = model.Name{"t3"},
                  body = model.Type{
                    forall = model.ForallType{
                      parameter = model.Name{"t4"},
                      body = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            application = model.ApplicationType{
                              function = model.Type{
                                application = model.ApplicationType{
                                  function = model.Type{
                                    application = model.ApplicationType{
                                      function = model.Type{
                                        variable = testTypes.testTypeTripleName},
                                      argument = model.Type{
                                        variable = model.Name{"t0"}}}},
                                  argument = model.Type{
                                    application = model.ApplicationType{
                                      function = model.Type{
                                        application = model.ApplicationType{
                                          function = model.Type{
                                            variable = testTypes.testTypeEitherName},
                                          argument = model.Type{
                                            application = model.ApplicationType{
                                              function = model.Type{
                                                variable = testTypes.testTypeLatLonPolyName},
                                              argument = model.Type{
                                                variable = model.Name{"t1"}}}}}},
                                      argument = model.Type{
                                        application = model.ApplicationType{
                                          function = model.Type{
                                            application = model.ApplicationType{
                                              function = model.Type{
                                                application = model.ApplicationType{
                                                  function = model.Type{
                                                    variable = testTypes.testTypeTripleName},
                                                  argument = model.Type{
                                                    variable = model.Name{"t1"}}}},
                                              argument = model.Type{
                                                variable = model.Name{"t2"}}}},
                                          argument = model.Type{
                                            variable = model.Name{"t3"}}}}}}}},
                              argument = model.Type{
                                variable = model.Name{"t4"}}}},
                          codomain = model.Type{
                            variable = model.Name{"t1"}}}}}}}}}}}}}}
```

###### case Either with polymorphic let bindings

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"makeLeft"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  inject = model.Injection{
                    typeName = testTypes.testTypeEitherName,
                    field = model.Field{
                      name = model.Name{"left"},
                      term = model.Term{
                        variable = model.Name{"x"}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"makeRight"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  inject = model.Injection{
                    typeName = testTypes.testTypeEitherName,
                    field = model.Field{
                      name = model.Name{"right"},
                      term = model.Term{
                        variable = model.Name{"y"}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"flag"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  cases = model.CaseStatement{
                    typeName = testTypes.testTypeEitherName,
                    default = none⟨model.Term⟩,
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"left"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"n"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"makeRight"}},
                                argument = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      application = model.Application{
                                        function = model.Term{
                                          variable = model.Name{"hydra.core.lib.math.add"}},
                                        argument = model.Term{
                                          variable = model.Name{"n"}}}},
                                    argument = model.Term{
                                      literal = model.Literal{
                                        integer = model.IntegerValue{
                                          int32 = 10:int32}}}}}}}}}},
                      model.CaseAlternative{
                        name = model.Name{"right"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"s"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"makeLeft"}},
                                argument = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.strings.length"}},
                                    argument = model.Term{
                                      variable = model.Name{"s"}}}}}}}}}]}},
                argument = model.Term{
                  variable = model.Name{"flag"}}}}}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = testTypes.testTypeEitherName},
              argument = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}},
          argument = model.Type{
            literal = model.LiteralType{
              `string`}}}},
      codomain = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = testTypes.testTypeEitherName},
              argument = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}},
          argument = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}}}
```

##### Higher-order union eliminations

###### map match over list

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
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
              variable = model.Name{"hydra.core.lib.lists.map"}},
            argument = model.Term{
              cases = model.CaseStatement{
                typeName = testTypes.testTypeComparisonName,
                default = none⟨model.Term⟩,
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"lessThan"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          literal = model.Literal{
                            string = "less"}}}}},
                  model.CaseAlternative{
                    name = model.Name{"equalTo"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          literal = model.Literal{
                            string = "equal"}}}}},
                  model.CaseAlternative{
                    name = model.Name{"greaterThan"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          literal = model.Literal{
                            string = "greater"}}}}}]}}}},
        argument = model.Term{
          list = [
            model.Term{
              inject = model.Injection{
                typeName = testTypes.testTypeComparisonName,
                field = model.Field{name = model.Name{"lessThan"}, term = model.Term{`unit`}}}},
            model.Term{
              inject = model.Injection{
                typeName = testTypes.testTypeComparisonName,
                field = model.Field{name = model.Name{"equalTo"}, term = model.Term{`unit`}}}}]}}})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
```

###### compose match with other functions

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"comp"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.length"}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  cases = model.CaseStatement{
                    typeName = testTypes.testTypeComparisonName,
                    default = none⟨model.Term⟩,
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"lessThan"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"x"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              literal = model.Literal{
                                string = "less"}}}}},
                      model.CaseAlternative{
                        name = model.Name{"equalTo"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"x"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              literal = model.Literal{
                                string = "equal"}}}}},
                      model.CaseAlternative{
                        name = model.Name{"greaterThan"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"x"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              literal = model.Literal{
                                string = "greater"}}}}}]}},
                argument = model.Term{
                  variable = model.Name{"comp"}}}}}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeComparisonName},
      codomain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

###### match in lambda body

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"unionValue"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              cases = model.CaseStatement{
                typeName = testTypes.testTypeNumberName,
                default = none⟨model.Term⟩,
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"int"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"i"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"i"}}}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 1:int32}}}}}}}},
                  model.CaseAlternative{
                    name = model.Name{"float"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"f"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 0:int32}}}}}}]}},
            argument = model.Term{
              variable = model.Name{"unionValue"}}}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeNumberName},
      codomain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

##### Recursive union eliminations

###### match HydraType recursively

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      cases = model.CaseStatement{
        typeName = testTypes.testTypeHydraTypeName,
        default = none⟨model.Term⟩,
        cases = [
          model.CaseAlternative{
            name = model.Name{"literal"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"lit"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      cases = model.CaseStatement{
                        typeName = testTypes.testTypeHydraLiteralTypeName,
                        default = none⟨model.Term⟩,
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"boolean"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"b"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.literals.printBoolean"}},
                                    argument = model.Term{
                                      variable = model.Name{"b"}}}}}}},
                          model.CaseAlternative{
                            name = model.Name{"string"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"s"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{variable = model.Name{"s"}}}}}]}},
                    argument = model.Term{
                      variable = model.Name{"lit"}}}}}}},
          model.CaseAlternative{
            name = model.Name{"list"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"nested"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    string = "list"}}}}}]}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeHydraTypeName},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

#### Wrap eliminations

##### Monomorphic unwrapping

###### unwrap string alias

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{unwrap = testTypes.testTypeStringAliasName})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeStringAliasName},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

##### Polymorphic unwrapping

###### unwrap polymorphic wrapper

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{unwrap = testTypes.testTypePolymorphicWrapperName})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = testTypes.testTypePolymorphicWrapperName},
              argument = model.Type{
                variable = model.Name{"t0"}}}},
          codomain = model.Type{
            list = model.Type{
              variable = model.Name{"t0"}}}}}}}
```

##### Unwrap eliminations in applications

###### unwrap applied to wrapped term

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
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
                string = "hello"}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

###### unwrap polymorphic applied

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{unwrap = testTypes.testTypePolymorphicWrapperName},
        argument = model.Term{
          wrap = model.WrappedTerm{
            typeName = testTypes.testTypePolymorphicWrapperName,
            body = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}}}})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

##### Unwrap in complex contexts

###### unwrap in let binding

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"unwrapper"},
            term = model.Term{unwrap = testTypes.testTypeStringAliasName},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"wrapped"},
            term = model.Term{
              wrap = model.WrappedTerm{
                typeName = testTypes.testTypeStringAliasName,
                body = model.Term{
                  literal = model.Literal{
                    string = "test"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"unwrapper"}},
            argument = model.Term{
              variable = model.Name{"wrapped"}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

###### unwrap in tuple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (model.Term{unwrap = testTypes.testTypeStringAliasName}, model.Term{literal = model.Literal{string = "context"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = testTypes.testTypeStringAliasName},
          codomain = model.Type{
            literal = model.LiteralType{
              `string`}}}},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

###### unwrap in lambda

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"wrapped"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              unwrap = testTypes.testTypeStringAliasName},
            argument = model.Term{
              variable = model.Name{"wrapped"}}}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeStringAliasName},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

##### Multi-parameter polymorphic unwrappers

###### unwrap symmetric triple to tuple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"st"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          pair = (
              model.Term{
                application = model.Application{
                  function = model.Term{
                    project = model.Projection{
                      typeName = testTypes.testTypeTripleName,
                      fieldName = model.Name{"first"}}},
                  argument = model.Term{
                    application = model.Application{
                      function = model.Term{
                        unwrap = testTypes.testTypeSymmetricTripleName},
                      argument = model.Term{
                        variable = model.Name{"st"}}}}}},
              model.Term{
                application = model.Application{
                  function = model.Term{
                    project = model.Projection{
                      typeName = testTypes.testTypeTripleName,
                      fieldName = model.Name{"third"}}},
                  argument = model.Term{
                    application = model.Application{
                      function = model.Term{
                        unwrap = testTypes.testTypeSymmetricTripleName},
                      argument = model.Term{
                        variable = model.Name{"st"}}}}}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"t1"},
          body = model.Type{
            function = model.FunctionType{
              domain = model.Type{
                application = model.ApplicationType{
                  function = model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        variable = testTypes.testTypeSymmetricTripleName},
                      argument = model.Type{
                        variable = model.Name{"t0"}}}},
                  argument = model.Type{
                    variable = model.Name{"t1"}}}},
              codomain = model.Type{
                pair = model.PairType{
                  first = model.Type{
                    variable = model.Name{"t0"}},
                  second = model.Type{
                    variable = model.Name{"t0"}}}}}}}}}}
```

###### unwrap and collect edges in set

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"getEdge"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"st"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      project = model.Projection{
                        typeName = testTypes.testTypeTripleName,
                        fieldName = model.Name{"second"}}},
                    argument = model.Term{
                      application = model.Application{
                        function = model.Term{
                          unwrap = testTypes.testTypeSymmetricTripleName},
                        argument = model.Term{
                          variable = model.Name{"st"}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"triples"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.sets.map"}},
                    argument = model.Term{
                      variable = model.Name{"getEdge"}}}},
                argument = model.Term{
                  variable = model.Name{"triples"}}}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"t1"},
          body = model.Type{
            function = model.FunctionType{
              domain = model.Type{
                set = model.Type{
                  application = model.ApplicationType{
                    function = model.Type{
                      application = model.ApplicationType{
                        function = model.Type{
                          variable = testTypes.testTypeSymmetricTripleName},
                        argument = model.Type{
                          variable = model.Name{"t0"}}}},
                    argument = model.Type{
                      variable = model.Name{"t1"}}}}},
              codomain = model.Type{
                set = model.Type{
                  variable = model.Name{"t1"}}}}}}}}}
```

###### unwrap with maybe to handle optional symmetric triple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"mst"},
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
                      variable = model.Name{"mst"}}}},
                argument = model.Term{
                  optional = none⟨model.Term⟩}}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"st"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  optional = given model.Term{
                      application = model.Application{
                        function = model.Term{
                          project = model.Projection{
                            typeName = testTypes.testTypeTripleName,
                            fieldName = model.Name{"second"}}},
                        argument = model.Term{
                          application = model.Application{
                            function = model.Term{
                              unwrap = testTypes.testTypeSymmetricTripleName},
                            argument = model.Term{
                              variable = model.Name{"st"}}}}}}}}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"t1"},
          body = model.Type{
            function = model.FunctionType{
              domain = model.Type{
                optional = model.Type{
                  application = model.ApplicationType{
                    function = model.Type{
                      application = model.ApplicationType{
                        function = model.Type{
                          variable = testTypes.testTypeSymmetricTripleName},
                        argument = model.Type{
                          variable = model.Name{"t0"}}}},
                    argument = model.Type{
                      variable = model.Name{"t1"}}}}},
              codomain = model.Type{
                optional = model.Type{
                  variable = model.Name{"t1"}}}}}}}}}
```

##### Chained unwrapping

###### unwrap then process

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"wrapped"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.strings.concat2"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      unwrap = testTypes.testTypeStringAliasName},
                    argument = model.Term{
                      variable = model.Name{"wrapped"}}}}}},
            argument = model.Term{
              literal = model.Literal{
                string = " suffix"}}}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = testTypes.testTypeStringAliasName},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

###### unwrap polymorphic then map

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"wrappedList"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.map"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.add"}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}}}}}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  unwrap = testTypes.testTypePolymorphicWrapperName},
                argument = model.Term{
                  variable = model.Name{"wrappedList"}}}}}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        application = model.ApplicationType{
          function = model.Type{
            variable = testTypes.testTypePolymorphicWrapperName},
          argument = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}},
      codomain = model.Type{
        list = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}}
```

##### Multiple unwrap operations

###### unwrap different types

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"stringWrapped"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"listWrapped"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              pair = (
                  model.Term{
                    application = model.Application{
                      function = model.Term{unwrap = testTypes.testTypeStringAliasName},
                      argument = model.Term{variable = model.Name{"stringWrapped"}}}},
                  model.Term{
                    application = model.Application{
                      function = model.Term{unwrap = testTypes.testTypePolymorphicWrapperName},
                      argument = model.Term{variable = model.Name{"listWrapped"}}}})⟨model.Term⟩⟨model.Term⟩}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = testTypes.testTypeStringAliasName},
          codomain = model.Type{
            function = model.FunctionType{
              domain = model.Type{
                application = model.ApplicationType{
                  function = model.Type{
                    variable = testTypes.testTypePolymorphicWrapperName},
                  argument = model.Type{
                    variable = model.Name{"t0"}}}},
              codomain = model.Type{
                pair = model.PairType{
                  first = model.Type{
                    literal = model.LiteralType{
                      `string`}},
                  second = model.Type{
                    list = model.Type{
                      variable = model.Name{"t0"}}}}}}}}}}}
```
