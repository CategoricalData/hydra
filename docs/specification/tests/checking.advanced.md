<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.checking.advanced

Generated from the kernel test module `hydra.core.test.checking.advanced` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/checking/advanced.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.inference as inference
import hydra.core.lib.eithers as eithers
import hydra.core.lib.maps as maps
import hydra.core.lib.pairs as pairs
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.scoping as scoping
import hydra.core.test.testGraph as testGraph
import hydra.core.test.testTypes as testTypes
import hydra.core.testing as testing
```

## Advanced

### Annotated terms

#### Top-level annotations

##### annotated literal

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
      annotated = model.AnnotatedTerm{
        body = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

##### annotated list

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
      annotated = model.AnnotatedTerm{
        body = model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
```

##### annotated record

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
      annotated = model.AnnotatedTerm{
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypePersonName,
            fields = [
              model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "John"}}},
              model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Doe"}}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 25:int32}}}}]}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.type model.Type{variable = testTypes.testTypePersonName}
```

##### annotated lambda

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
      annotated = model.AnnotatedTerm{
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              variable = model.Name{"x"}}}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            variable = model.Name{"t0"}}}}}}
```

#### Nested annotations

##### annotation within annotation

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
      annotated = model.AnnotatedTerm{
        body = model.Term{
          annotated = model.AnnotatedTerm{
            body = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 100:int32}}},
            annotation = model.Term{
              map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                  (λn:model.Name. model.Term{
                      variable = n})
                  map{}⟨model.Name⟩⟨model.Term⟩}}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

##### annotated terms in tuple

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
            annotated = model.AnnotatedTerm{
              body = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 1:int32}}},
              annotation = model.Term{
                map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                    (λn:model.Name. model.Term{variable = n})
                    map{}⟨model.Name⟩⟨model.Term⟩}}},
          model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{literal = model.Literal{string = "hello"}},
              annotation = model.Term{
                map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                    (λn:model.Name. model.Term{variable = n})
                    map{}⟨model.Name⟩⟨model.Term⟩}}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

##### annotated term in function application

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
          annotated = model.AnnotatedTerm{
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}},
            annotation = model.Term{
              map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                  (λn:model.Name. model.Term{
                      variable = n})
                  map{}⟨model.Name⟩⟨model.Term⟩}}},
        argument = model.Term{
          annotated = model.AnnotatedTerm{
            body = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}},
            annotation = model.Term{
              map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                  (λn:model.Name. model.Term{
                      variable = n})
                  map{}⟨model.Name⟩⟨model.Term⟩}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

#### Annotations in complex contexts

##### annotated let binding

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
            name = model.Name{"x"},
            term = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 5:int32}}},
                annotation = model.Term{
                  map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                      (λn:model.Name. model.Term{
                          variable = n})
                      map{}⟨model.Name⟩⟨model.Term⟩}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "world"}},
                annotation = model.Term{
                  map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                      (λn:model.Name. model.Term{
                          variable = n})
                      map{}⟨model.Name⟩⟨model.Term⟩}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          annotated = model.AnnotatedTerm{
            body = model.Term{
              pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}})⟨model.Term⟩⟨model.Term⟩},
            annotation = model.Term{
              map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                  (λn:model.Name. model.Term{
                      variable = n})
                  map{}⟨model.Name⟩⟨model.Term⟩}}}}})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

##### annotated record fields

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
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "Alice"}},
                annotation = model.Term{
                  map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                      (λn:model.Name. model.Term{
                          variable = n})
                      map{}⟨model.Name⟩⟨model.Term⟩}}}},
          model.Field{
            name = model.Name{"lastName"},
            term = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    string = "Smith"}},
                annotation = model.Term{
                  map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                      (λn:model.Name. model.Term{
                          variable = n})
                      map{}⟨model.Name⟩⟨model.Term⟩}}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 30:int32}}},
                annotation = model.Term{
                  map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                      (λn:model.Name. model.Term{
                          variable = n})
                      map{}⟨model.Name⟩⟨model.Term⟩}}}}]}})
expected: print.model.type model.Type{variable = testTypes.testTypePersonName}
```

##### annotated function in application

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
            name = model.Name{"add"},
            term = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}},
                annotation = model.Term{
                  map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                      (λn:model.Name. model.Term{
                          variable = n})
                      map{}⟨model.Name⟩⟨model.Term⟩}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"add"}},
                argument = model.Term{
                  annotated = model.AnnotatedTerm{
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 10:int32}}},
                    annotation = model.Term{
                      map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                          (λn:model.Name. model.Term{
                              variable = n})
                          map{}⟨model.Name⟩⟨model.Term⟩}}}}},
            argument = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 20:int32}}},
                annotation = model.Term{
                  map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                      (λn:model.Name. model.Term{
                          variable = n})
                      map{}⟨model.Name⟩⟨model.Term⟩}}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```
