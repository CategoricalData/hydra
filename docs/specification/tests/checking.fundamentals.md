<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.checking.fundamentals

Generated from the kernel test module `hydra.core.test.checking.fundamentals` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/checking/fundamentals.hydra`), which is the normative source.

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

## Fundamentals

### Literals

#### Boolean literals

##### true

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{literal = model.Literal{boolean = true}})
expected: print.model.type model.Type{literal = model.LiteralType{`boolean`}}
```

##### false

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{literal = model.Literal{boolean = false}})
expected: print.model.type model.Type{literal = model.LiteralType{`boolean`}}
```

#### String literals

##### simple string

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{literal = model.Literal{string = "hello"}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

##### empty string

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{literal = model.Literal{string = ""}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

##### unicode string

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{literal = model.Literal{string = "café"}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

#### Integer literals

##### bigint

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
    model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 42:bigint}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`bigint`}}}
```

##### int8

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
    model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 127:int8}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
```

##### int16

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
    model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 32767:int16}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int16`}}}
```

##### int32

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
    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2147483647:int32}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

##### int64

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
    model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 9223372036854775807:int64}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int64`}}}
```

##### uint8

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
    model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 255:uint8}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}}
```

##### uint16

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
    model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 65535:uint16}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint16`}}}
```

##### uint32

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
    model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 4294967295:uint32}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}}
```

##### uint64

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
    model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 18446744073709551615:uint64}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint64`}}}
```

#### Float literals

##### float32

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
    model.Term{literal = model.Literal{float = model.FloatValue{float32 = 2.71828:float32}}})
expected: print.model.type model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
```

##### float64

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
    model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.41421:float64}}})
expected: print.model.type model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
```

#### Binary literals

##### binary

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
    model.Term{literal = model.Literal{binary = "SGVsbG8gV29ybGQ=":binary}})
expected: print.model.type model.Type{literal = model.LiteralType{`binary`}}
```

#### Literals in complex contexts

##### literals in tuple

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
          model.Term{literal = model.Literal{boolean = true}},
          model.Term{
            pair = (
                model.Term{literal = model.Literal{string = "test"}},
                model.Term{
                  pair = (
                      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                      model.Term{literal = model.Literal{float = model.FloatValue{float32 = 3.14:float32}}})⟨model.Term⟩⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{`boolean`}},
      second = model.Type{
        pair = model.PairType{
          first = model.Type{
            literal = model.LiteralType{
              `string`}},
          second = model.Type{
            pair = model.PairType{
              first = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}},
              second = model.Type{
                literal = model.LiteralType{
                  float = model.FloatType{
                    `float32`}}}}}}}}}
```

##### literals in list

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
        model.Term{literal = model.Literal{string = "one"}},
        model.Term{literal = model.Literal{string = "two"}},
        model.Term{literal = model.Literal{string = "three"}}]})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
```

### Variables

#### Simple variable lookup

##### int variable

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
        body = model.Term{variable = model.Name{"x"}}}})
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

##### variable in let binding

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
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

##### multiple variables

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
            term = model.Term{literal = model.Literal{string = "hello"}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{`string`}},
      second = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

#### Variable scoping

##### lambda parameter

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
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              variable = model.Name{"x"}}}}}})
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
                    variable = model.Name{"t0"}}}}}}}}}}
```

##### let binding scope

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
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"y"},
                term = model.Term{literal = model.Literal{string = "hello"}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{variable = model.Name{"x"}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

##### variable shadowing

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
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{variable = model.Name{"x"}}}}}})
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

##### nested scoping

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
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"y"},
                term = model.Term{variable = model.Name{"x"}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"z"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  pair = (
                      model.Term{variable = model.Name{"x"}},
                      model.Term{
                        pair = (model.Term{variable = model.Name{"y"}}, model.Term{variable = model.Name{"z"}})⟨model.Term⟩⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩}}}}}}})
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
                    pair = model.PairType{
                      first = model.Type{
                        variable = model.Name{"t0"}},
                      second = model.Type{
                        pair = model.PairType{
                          first = model.Type{
                            variable = model.Name{"t0"}},
                          second = model.Type{
                            variable = model.Name{"t1"}}}}}}}}}}}}}}
```

#### Polymorphic variables

##### polymorphic function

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
            name = model.Name{"id"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"id"}}}})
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

##### polymorphic application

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
            name = model.Name{"id"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          pair = (
              model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"id"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}},
              model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"id"}},
                  argument = model.Term{literal = model.Literal{string = "test"}}}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

##### higher order polymorphic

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
            name = model.Name{"apply"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"f"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"f"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"apply"}}}})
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
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    variable = model.Name{"t1"}}}},
              codomain = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    variable = model.Name{"t1"}}}}}}}}}}
```

#### Variables in complex contexts

##### variable in record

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
          record = model.Record{
            typeName = testTypes.testTypePersonName,
            fields = [
              model.Field{name = model.Name{"firstName"}, term = model.Term{variable = model.Name{"name"}}},
              model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Doe"}}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 25:int32}}}}]}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{literal = model.LiteralType{`string`}},
      codomain = model.Type{variable = testTypes.testTypePersonName}}}
```

##### variable in list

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
          list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"x"}}]}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            list = model.Type{
              variable = model.Name{"t0"}}}}}}}
```

##### variable in map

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
        parameter = model.Name{"key"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"value"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              map = map{
                model.Term{variable = model.Name{"key"}} = model.Term{variable = model.Name{"value"}}}}}}}})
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
                    map = model.MapType{
                      keys = model.Type{
                        variable = model.Name{"t0"}},
                      values = model.Type{
                        variable = model.Name{"t1"}}}}}}}}}}}}
```

##### variable in optional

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
        body = model.Term{optional = given model.Term{variable = model.Name{"x"}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            optional = model.Type{
              variable = model.Name{"t0"}}}}}}}
```

#### Recursive variables

##### simple recursion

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
            name = model.Name{"f"},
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
                          int32 = 1:int32}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}},
      codomain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

##### mutual recursion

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
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"g"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"g"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.add"}},
                        argument = model.Term{
                          variable = model.Name{"y"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}},
      codomain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

### Lambdas

#### Simple lambdas

##### identity function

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
        body = model.Term{variable = model.Name{"x"}}}})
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

##### constant function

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
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}}}
```

#### Multi-parameter lambdas

##### two parameters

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
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              variable = model.Name{"x"}}}}}})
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
                    variable = model.Name{"t0"}}}}}}}}}}
```

##### three parameters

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
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"z"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"y"}}}}}}}})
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
                            variable = model.Name{"t1"}}}}}}}}}}}}}}
```

##### parameter reuse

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
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              pair = (
                  model.Term{variable = model.Name{"x"}},
                  model.Term{
                    pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}})⟨model.Term⟩⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩}}}}})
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
                    pair = model.PairType{
                      first = model.Type{
                        variable = model.Name{"t0"}},
                      second = model.Type{
                        pair = model.PairType{
                          first = model.Type{
                            variable = model.Name{"t0"}},
                          second = model.Type{
                            variable = model.Name{"t1"}}}}}}}}}}}}}}
```

#### Lambdas with operations

##### lambda with primitive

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
                  int32 = 1:int32}}}}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}},
      codomain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

##### lambda with application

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
        parameter = model.Name{"f"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"f"}},
                argument = model.Term{
                  variable = model.Name{"x"}}}}}}}})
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
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    variable = model.Name{"t1"}}}},
              codomain = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    variable = model.Name{"t1"}}}}}}}}}}
```

##### lambda with construction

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
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}})⟨model.Term⟩⟨model.Term⟩}}}}})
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
                    pair = model.PairType{
                      first = model.Type{
                        variable = model.Name{"t0"}},
                      second = model.Type{
                        variable = model.Name{"t1"}}}}}}}}}}}}
```

#### Nested lambdas

##### lambda returning lambda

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
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"z"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}}}})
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
                            variable = model.Name{"t0"}}}}}}}}}}}}}}
```

##### lambda with let binding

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
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"y"},
                term = model.Term{variable = model.Name{"x"}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{variable = model.Name{"y"}}}}}})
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

##### lambda with inner lambda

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
        parameter = model.Name{"outer"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"inner"},
                term = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{variable = model.Name{"x"}}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"inner"}},
                argument = model.Term{
                  variable = model.Name{"outer"}}}}}}}})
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

#### Lambdas in complex contexts

##### lambda in tuple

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
            lambda = model.Lambda{
              parameter = model.Name{"x"},
              domain = none⟨model.Type⟩,
              body = model.Term{variable = model.Name{"x"}}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        pair = model.PairType{
          first = model.Type{
            function = model.FunctionType{
              domain = model.Type{
                variable = model.Name{"t0"}},
              codomain = model.Type{
                variable = model.Name{"t0"}}}},
          second = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}}}
```

##### lambda in list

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
                      int32 = 1:int32}}}}}}},
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.mul"}},
                    argument = model.Term{
                      variable = model.Name{"y"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 2:int32}}}}}}}]})
expected: print.model.type
  model.Type{
    list = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        codomain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}}
```

##### lambda in record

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
          record = model.Record{
            typeName = testTypes.testTypePersonName,
            fields = [
              model.Field{name = model.Name{"firstName"}, term = model.Term{variable = model.Name{"name"}}},
              model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Doe"}}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{literal = model.LiteralType{`string`}},
      codomain = model.Type{variable = testTypes.testTypePersonName}}}
```

#### Higher-order lambdas

##### function composition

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
        parameter = model.Name{"f"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"g"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"f"}},
                    argument = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"g"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}}}}}}})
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
                            variable = model.Name{"t0"}}}},
                      codomain = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            variable = model.Name{"t2"}},
                          codomain = model.Type{
                            variable = model.Name{"t1"}}}}}}}}}}}}}}
```

##### function application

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
        parameter = model.Name{"f"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"f"}},
                argument = model.Term{
                  variable = model.Name{"x"}}}}}}}})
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
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    variable = model.Name{"t1"}}}},
              codomain = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    variable = model.Name{"t1"}}}}}}}}}}
```

##### curried function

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
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"z"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                            argument = model.Term{
                              variable = model.Name{"x"}}}},
                        argument = model.Term{
                          variable = model.Name{"y"}}}},
                    argument = model.Term{
                      variable = model.Name{"z"}}}}}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            literal = model.LiteralType{
              `boolean`}},
          codomain = model.Type{
            function = model.FunctionType{
              domain = model.Type{
                variable = model.Name{"t0"}},
              codomain = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    variable = model.Name{"t0"}}}}}}}}}}
```

### Applications

#### Simple function applications

##### identity application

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
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              variable = model.Name{"x"}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

##### primitive application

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
              variable = model.Name{"hydra.core.lib.math.add"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 10:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 20:int32}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

##### string concatenation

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
              variable = model.Name{"hydra.core.lib.strings.concat2"}},
            argument = model.Term{
              literal = model.Literal{
                string = "hello"}}}},
        argument = model.Term{literal = model.Literal{string = "world"}}}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

#### Partial applications

##### partially applied add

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
        function = model.Term{variable = model.Name{"hydra.core.lib.math.add"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}},
      codomain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

##### partially applied string cat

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
          variable = model.Name{"hydra.core.lib.strings.concat2"}},
        argument = model.Term{literal = model.Literal{string = "prefix"}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{literal = model.LiteralType{`string`}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

#### Higher-order applications

##### apply function to function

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
            name = model.Name{"apply"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"f"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"f"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"double"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"n"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.mul"}},
                        argument = model.Term{
                          variable = model.Name{"n"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 2:int32}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"apply"}},
                argument = model.Term{
                  variable = model.Name{"double"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

##### function composition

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
            name = model.Name{"compose"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"f"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"g"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"f"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"g"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}}}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"add1"},
            term = model.Term{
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
                          int32 = 1:int32}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"mul2"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"n"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.mul"}},
                        argument = model.Term{
                          variable = model.Name{"n"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 2:int32}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"compose"}},
                    argument = model.Term{
                      variable = model.Name{"add1"}}}},
                argument = model.Term{
                  variable = model.Name{"mul2"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

#### Polymorphic applications

##### polymorphic identity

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
            name = model.Name{"id"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          pair = (
              model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"id"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}},
              model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"id"}},
                  argument = model.Term{literal = model.Literal{string = "hello"}}}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

##### polymorphic const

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
            name = model.Name{"const"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"y"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"const"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "keep"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 999:int32}}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

##### polymorphic flip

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
            name = model.Name{"flip"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"f"},
                domain = none⟨model.Type⟩,
                body = model.Term{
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
                                  variable = model.Name{"y"}}}},
                            argument = model.Term{
                              variable = model.Name{"x"}}}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"flip"}},
                    argument = model.Term{
                      variable = model.Name{"hydra.core.lib.strings.concat2"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "world"}}}},
            argument = model.Term{
              literal = model.Literal{
                string = "hello"}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

#### Applications in complex contexts

##### application in tuple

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
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.math.add"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 1:int32}}}}},
              argument = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 2:int32}}}}},
          model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.strings.concat2"}},
                  argument = model.Term{
                    literal = model.Literal{
                      string = "a"}}}},
              argument = model.Term{literal = model.Literal{string = "b"}}}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

##### application in record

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
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.strings.concat2"}},
                    argument = model.Term{
                      literal = model.Literal{
                        string = "John"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "ny"}}}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Doe"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.add"}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 20:int32}}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 5:int32}}}}}}]}})
expected: print.model.type model.Type{variable = testTypes.testTypePersonName}
```

##### application in let binding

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
            name = model.Name{"result"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.mul"}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 6:int32}}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 7:int32}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"result"}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

##### nested applications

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
              variable = model.Name{"hydra.core.lib.math.add"}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.mul"}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 3:int32}}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 4:int32}}}}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 2:int32}}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

#### Applications with complex arguments

##### application with record argument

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
            name = model.Name{"getName"},
            term = model.Term{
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
                      variable = model.Name{"person"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"getName"}},
            argument = model.Term{
              record = model.Record{
                typeName = testTypes.testTypePersonName,
                fields = [
                  model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
                  model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
                  model.Field{
                    name = model.Name{"age"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 25:int32}}}}]}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

##### application with list argument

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
            name = model.Name{"maybeHead"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"xs"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.lists.head"}},
                    argument = model.Term{
                      variable = model.Name{"xs"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"maybeHead"}},
            argument = model.Term{
              list = [model.Term{literal = model.Literal{string = "first"}}, model.Term{literal = model.Literal{string = "second"}}]}}}}})
expected: print.model.type model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
```

### Let terms

#### Simple let bindings

##### single binding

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
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

##### multiple bindings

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
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{literal = model.Literal{string = "hello"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

#### Let terms with shadowing

##### lambda parameter shadowing let binding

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
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{variable = model.Name{"x"}}}}}})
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

##### nested lambda shadowing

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
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"y"},
                term = model.Term{variable = model.Name{"x"}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}})⟨model.Term⟩⟨model.Term⟩}}}}}}})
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
                    pair = model.PairType{
                      first = model.Type{
                        variable = model.Name{"t1"}},
                      second = model.Type{
                        variable = model.Name{"t0"}}}}}}}}}}}}
```

##### multiple levels of let shadowing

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
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"x"},
                term = model.Term{literal = model.Literal{string = "second"}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{boolean = true}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  variable = model.Name{"x"}}}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{`boolean`}}
```

##### let shadowing with lambda and reference to outer binding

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
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"z"},
                    term = model.Term{variable = model.Name{"y"}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"z"}})⟨model.Term⟩⟨model.Term⟩}}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            pair = model.PairType{
              first = model.Type{
                variable = model.Name{"t0"}},
              second = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}}}}}
```

#### Recursive bindings

##### simple arithmetic recursion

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
            name = model.Name{"double"},
            term = model.Term{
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
                      variable = model.Name{"n"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"double"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

#### Mutual recursion

##### mutually recursive data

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
            name = model.Name{"listA"},
            term = model.Term{
              record = model.Record{
                typeName = testTypes.testTypeBuddyListAName,
                fields = [
                  model.Field{
                    name = model.Name{"head"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
                  model.Field{name = model.Name{"tail"}, term = model.Term{optional = given model.Term{variable = model.Name{"listB"}}}}]}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"listB"},
            term = model.Term{
              record = model.Record{
                typeName = testTypes.testTypeBuddyListBName,
                fields = [
                  model.Field{
                    name = model.Name{"head"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}},
                  model.Field{name = model.Name{"tail"}, term = model.Term{optional = none⟨model.Term⟩}}]}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"listA"}}}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{variable = testTypes.testTypeBuddyListAName},
      argument = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

##### (monomorphic) mutually recursive functions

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
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"g"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"g"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.add"}},
                        argument = model.Term{
                          variable = model.Name{"y"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"f"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

#### Nested let terms

##### monomorphic nesting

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
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"y"},
                term = model.Term{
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
                          int32 = 2:int32}}}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"z"},
                    term = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.math.mul"}},
                            argument = model.Term{
                              variable = model.Name{"y"}}}},
                        argument = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 3:int32}}}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  variable = model.Name{"z"}}}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

##### polymorphic nesting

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
            name = model.Name{"id"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"apply"},
                term = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"f"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"f"}},
                            argument = model.Term{
                              variable = model.Name{"x"}}}}}}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"apply"}},
                    argument = model.Term{
                      variable = model.Name{"id"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "test"}}}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

##### variable capture avoidance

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
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"y"},
                    term = model.Term{variable = model.Name{"x"}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  variable = model.Name{"y"}}}}}}}})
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

##### simple let in lambda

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
        parameter = model.Name{"z"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"y"},
                term = model.Term{variable = model.Name{"z"}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{variable = model.Name{"y"}}}}}})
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

#### Let with complex expressions

##### let in record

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
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"first"},
                    term = model.Term{literal = model.Literal{string = "John"}},
                    typeScheme = none⟨model.TypeScheme⟩},
                  model.Binding{
                    name = model.Name{"middle"},
                    term = model.Term{literal = model.Literal{string = "Q"}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.strings.concat2"}},
                        argument = model.Term{
                          variable = model.Name{"first"}}}},
                    argument = model.Term{
                      variable = model.Name{"middle"}}}}}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Doe"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}})
expected: print.model.type model.Type{variable = testTypes.testTypePersonName}
```

##### let in function application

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
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}},
                argument = model.Term{
                  variable = model.Name{"x"}}}},
            argument = model.Term{
              variable = model.Name{"y"}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

##### polymorphic let binding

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
            name = model.Name{"id"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          pair = (
              model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"id"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}},
              model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"id"}},
                  argument = model.Term{literal = model.Literal{string = "hello"}}}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

##### composition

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
            name = model.Name{"compose"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"f"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"g"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"f"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"g"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}}}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"add1"},
            term = model.Term{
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
                          int32 = 1:int32}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"double"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"n"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.mul"}},
                        argument = model.Term{
                          variable = model.Name{"n"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 2:int32}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"compose"}},
                    argument = model.Term{
                      variable = model.Name{"add1"}}}},
                argument = model.Term{
                  variable = model.Name{"double"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

### Primitives

#### Nullary primitives

##### empty map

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
    model.Term{variable = model.Name{"hydra.core.lib.maps.empty"}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"t1"},
          body = model.Type{
            map = model.MapType{
              keys = model.Type{
                variable = model.Name{"t0"}},
              values = model.Type{
                variable = model.Name{"t1"}}}}}}}}
```

##### empty set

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
    model.Term{variable = model.Name{"hydra.core.lib.sets.empty"}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{set = model.Type{variable = model.Name{"t0"}}}}}
```

#### Unary primitives

##### lists maybeHead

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
    model.Term{variable = model.Name{"hydra.core.lib.lists.head"}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            list = model.Type{
              variable = model.Name{"t0"}}},
          codomain = model.Type{
            optional = model.Type{
              variable = model.Name{"t0"}}}}}}}
```

##### math neg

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
    model.Term{variable = model.Name{"hydra.core.lib.math.negate"}})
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

##### logic not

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
    model.Term{variable = model.Name{"hydra.core.lib.logic.not"}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{literal = model.LiteralType{`boolean`}},
      codomain = model.Type{literal = model.LiteralType{`boolean`}}}}
```

#### Binary primitives

##### math add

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
    model.Term{variable = model.Name{"hydra.core.lib.math.add"}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            function = model.FunctionType{
              domain = model.Type{
                variable = model.Name{"t0"}},
              codomain = model.Type{
                variable = model.Name{"t0"}}}}}}}}
```

##### lists cons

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
    model.Term{variable = model.Name{"hydra.core.lib.lists.cons"}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            function = model.FunctionType{
              domain = model.Type{
                list = model.Type{
                  variable = model.Name{"t0"}}},
              codomain = model.Type{
                list = model.Type{
                  variable = model.Name{"t0"}}}}}}}}}
```

##### maps insert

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
    model.Term{variable = model.Name{"hydra.core.lib.maps.insert"}})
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
                            variable = model.Name{"t1"}}}}}}}}}}}}}}
```

#### Ternary primitives

##### logic ifElse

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
    model.Term{variable = model.Name{"hydra.core.lib.logic.ifElse"}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            literal = model.LiteralType{
              `boolean`}},
          codomain = model.Type{
            function = model.FunctionType{
              domain = model.Type{
                variable = model.Name{"t0"}},
              codomain = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    variable = model.Name{"t0"}}}}}}}}}}
```

##### lists foldl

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
    model.Term{variable = model.Name{"hydra.core.lib.lists.foldl"}})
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
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        variable = model.Name{"t1"}},
                      codomain = model.Type{
                        variable = model.Name{"t0"}}}}}},
              codomain = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        list = model.Type{
                          variable = model.Name{"t1"}}},
                      codomain = model.Type{
                        variable = model.Name{"t0"}}}}}}}}}}}}
```

#### Monomorphic vs polymorphic

##### monomorphic math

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
    model.Term{variable = model.Name{"hydra.core.lib.math.sqrt"}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        literal = model.LiteralType{
          float = model.FloatType{
            `float64`}}},
      codomain = model.Type{
        literal = model.LiteralType{
          float = model.FloatType{
            `float64`}}}}}
```

##### polymorphic identity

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
    model.Term{variable = model.Name{"hydra.core.lib.functions.identity"}})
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

##### polymorphic map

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
    model.Term{variable = model.Name{"hydra.core.lib.lists.map"}})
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
                    list = model.Type{
                      variable = model.Name{"t1"}}}}}}}}}}}
```

#### Higher-order primitives

##### lists map function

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
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.map"}},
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
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        list = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}},
      codomain = model.Type{
        list = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}}
```

##### lists filter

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
    model.Term{variable = model.Name{"hydra.core.lib.lists.filter"}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            function = model.FunctionType{
              domain = model.Type{
                variable = model.Name{"t0"}},
              codomain = model.Type{
                literal = model.LiteralType{
                  `boolean`}}}},
          codomain = model.Type{
            function = model.FunctionType{
              domain = model.Type{
                list = model.Type{
                  variable = model.Name{"t0"}}},
              codomain = model.Type{
                list = model.Type{
                  variable = model.Name{"t0"}}}}}}}}}
```

##### optionals cases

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
    model.Term{variable = model.Name{"hydra.core.lib.optionals.match"}})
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
                  variable = model.Name{"t0"}}},
              codomain = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t1"}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            variable = model.Name{"t0"}},
                          codomain = model.Type{
                            variable = model.Name{"t1"}}}},
                      codomain = model.Type{
                        variable = model.Name{"t1"}}}}}}}}}}}}
```

#### Primitives in complex contexts

##### primitive composition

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
            name = model.Name{"double"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.math.mul"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 2:int32}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"increment"},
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
                          int32 = 1:int32}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.map"}},
                argument = model.Term{
                  variable = model.Name{"double"}}}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.lists.map"}},
                    argument = model.Term{
                      variable = model.Name{"increment"}}}},
                argument = model.Term{
                  list = [
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}}}}}})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

##### nested higher-order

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
                          int32 = 1:int32}}}}}}}}},
        argument = model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}]}}})
expected: print.model.type
  model.Type{list = model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
```
