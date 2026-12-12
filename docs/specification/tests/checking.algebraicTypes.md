<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.checking.algebraicTypes

Generated from the kernel test module `hydra.core.test.checking.algebraicTypes` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/checking/algebraicTypes.hydra`), which is the normative source.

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

## Algebraic types

### Unit

#### Unit term

##### unit literal

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{`unit`})
expected: print.model.type model.Type{`unit`}
```

#### Unit term in polymorphic context

##### unit from lambda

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
    model.Term{lambda = model.Lambda{parameter = model.Name{"x"}, domain = none⟨model.Type⟩, body = model.Term{`unit`}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{`unit`}}}}}
```

### Pairs

#### Basic pairs

##### pair of int and string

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
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
          model.Term{literal = model.Literal{string = "hello"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

##### pair of string and boolean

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
      pair = (model.Term{literal = model.Literal{string = "test"}}, model.Term{literal = model.Literal{boolean = true}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{`string`}},
      second = model.Type{literal = model.LiteralType{`boolean`}}}}
```

##### pair of boolean and int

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
          model.Term{literal = model.Literal{boolean = false}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 100:int32}}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{`boolean`}},
      second = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

#### Polymorphic pairs

##### pair from lambda (first element)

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
          pair = (model.Term{variable = model.Name{"x"}}, model.Term{literal = model.Literal{string = "constant"}})⟨model.Term⟩⟨model.Term⟩}}})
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
                  `string`}}}}}}}}
```

##### pair from lambda (second element)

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
          pair = (model.Term{literal = model.Literal{string = "constant"}}, model.Term{variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}}})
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
                literal = model.LiteralType{
                  `string`}},
              second = model.Type{
                variable = model.Name{"t0"}}}}}}}}
```

##### pair from two lambdas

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

##### pair with repeated variable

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
          pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}}})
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
                variable = model.Name{"t0"}}}}}}}}
```

#### Pairs in complex contexts

##### pair in list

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
          pair = (
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
              model.Term{literal = model.Literal{string = "one"}})⟨model.Term⟩⟨model.Term⟩},
        model.Term{
          pair = (
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
              model.Term{literal = model.Literal{string = "two"}})⟨model.Term⟩⟨model.Term⟩}]})
expected: print.model.type
  model.Type{
    list = model.Type{
      pair = model.PairType{
        first = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        second = model.Type{literal = model.LiteralType{`string`}}}}}
```

##### pair in let binding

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
              pair = (
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                  model.Term{literal = model.Literal{string = "answer"}})⟨model.Term⟩⟨model.Term⟩},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"result"}}}})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

#### Nested pairs

##### pair of pairs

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
            pair = (
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{string = "one"}})⟨model.Term⟩⟨model.Term⟩},
          model.Term{
            pair = (
                model.Term{literal = model.Literal{boolean = true}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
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
      second = model.Type{
        pair = model.PairType{
          first = model.Type{
            literal = model.LiteralType{
              `boolean`}},
          second = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}}}
```

##### pair with list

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
            list = [
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
          model.Term{literal = model.Literal{string = "numbers"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{
        list = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

##### list of pairs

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
          pair = (
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
              model.Term{literal = model.Literal{string = "a"}})⟨model.Term⟩⟨model.Term⟩},
        model.Term{
          pair = (
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
              model.Term{literal = model.Literal{string = "b"}})⟨model.Term⟩⟨model.Term⟩}]})
expected: print.model.type
  model.Type{
    list = model.Type{
      pair = model.PairType{
        first = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        second = model.Type{literal = model.LiteralType{`string`}}}}}
```

#### Pairs with complex types

##### pair with record on first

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
                model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
                model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
                model.Field{
                  name = model.Name{"age"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{variable = model.Name{"Person"}},
      second = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

##### pair with record on second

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
          model.Term{literal = model.Literal{string = "name"}},
          model.Term{
            record = model.Record{
              typeName = model.Name{"Person"},
              fields = [
                model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Bob"}}},
                model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Jones"}}},
                model.Field{
                  name = model.Name{"age"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 25:int32}}}}]}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{`string`}},
      second = model.Type{variable = model.Name{"Person"}}}}
```

### Eithers

#### Left values

##### left int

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
      either = (left model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        either = model.EitherType{
          left = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}},
          right = model.Type{
            variable = model.Name{"t0"}}}}}}
```

##### left string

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
    model.Term{either = (left model.Term{literal = model.Literal{string = "error"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        either = model.EitherType{
          left = model.Type{
            literal = model.LiteralType{
              `string`}},
          right = model.Type{
            variable = model.Name{"t0"}}}}}}
```

##### left boolean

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
    model.Term{either = (left model.Term{literal = model.Literal{boolean = false}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        either = model.EitherType{
          left = model.Type{
            literal = model.LiteralType{
              `boolean`}},
          right = model.Type{
            variable = model.Name{"t0"}}}}}}
```

#### Right values

##### right int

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
      either = (right model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        either = model.EitherType{
          left = model.Type{
            variable = model.Name{"t0"}},
          right = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}}}
```

##### right string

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
    model.Term{either = (right model.Term{literal = model.Literal{string = "success"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        either = model.EitherType{
          left = model.Type{
            variable = model.Name{"t0"}},
          right = model.Type{
            literal = model.LiteralType{
              `string`}}}}}}
```

##### right boolean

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
    model.Term{either = (right model.Term{literal = model.Literal{boolean = true}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        either = model.EitherType{
          left = model.Type{
            variable = model.Name{"t0"}},
          right = model.Type{
            literal = model.LiteralType{
              `boolean`}}}}}}
```

#### Polymorphic eithers

##### left from lambda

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
          either = (left model.Term{variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}}})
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
                either = model.EitherType{
                  left = model.Type{
                    variable = model.Name{"t0"}},
                  right = model.Type{
                    variable = model.Name{"t1"}}}}}}}}}}
```

##### right from lambda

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
          either = (right model.Term{variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}}})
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
                either = model.EitherType{
                  left = model.Type{
                    variable = model.Name{"t1"}},
                  right = model.Type{
                    variable = model.Name{"t0"}}}}}}}}}}
```

##### either from two lambdas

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
        parameter = model.Name{"flag"},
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
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                        argument = model.Term{
                          variable = model.Name{"flag"}}}},
                    argument = model.Term{
                      either = (left model.Term{
                          variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}}},
                argument = model.Term{
                  either = (right model.Term{
                      variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}}}}}}})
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
                either = model.EitherType{
                  left = model.Type{
                    variable = model.Name{"t0"}},
                  right = model.Type{
                    variable = model.Name{"t0"}}}}}}}}}}
```

#### Eithers in complex contexts

##### either in list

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
        model.Term{either = (left model.Term{literal = model.Literal{string = "error"}})⟨model.Term⟩⟨model.Term⟩},
        model.Term{
          either = (right model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩}]})
expected: print.model.type
  model.Type{
    list = model.Type{
      either = model.EitherType{
        left = model.Type{literal = model.LiteralType{`string`}},
        right = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}}
```

##### either in let binding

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
              either = (right model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"result"}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        either = model.EitherType{
          left = model.Type{
            variable = model.Name{"t0"}},
          right = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}}}
```

#### Nested eithers

##### either of either (left left)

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
      either = (left model.Term{
          either = (left model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"t1"},
          body = model.Type{
            either = model.EitherType{
              left = model.Type{
                either = model.EitherType{
                  left = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  right = model.Type{
                    variable = model.Name{"t0"}}}},
              right = model.Type{
                variable = model.Name{"t1"}}}}}}}}
```

##### either of either (left right)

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
      either = (left model.Term{
          either = (right model.Term{literal = model.Literal{string = "nested"}})⟨model.Term⟩⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"t1"},
          body = model.Type{
            either = model.EitherType{
              left = model.Type{
                either = model.EitherType{
                  left = model.Type{
                    variable = model.Name{"t0"}},
                  right = model.Type{
                    literal = model.LiteralType{
                      `string`}}}},
              right = model.Type{
                variable = model.Name{"t1"}}}}}}}}
```

##### either of either (right)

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
    model.Term{either = (right model.Term{literal = model.Literal{boolean = true}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        either = model.EitherType{
          left = model.Type{
            variable = model.Name{"t0"}},
          right = model.Type{
            literal = model.LiteralType{
              `boolean`}}}}}}
```

##### either of list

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
      either = (left model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        either = model.EitherType{
          left = model.Type{
            list = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}},
          right = model.Type{
            variable = model.Name{"t0"}}}}}}
```

##### list of eithers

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
        model.Term{either = (left model.Term{literal = model.Literal{string = "a"}})⟨model.Term⟩⟨model.Term⟩},
        model.Term{
          either = (right model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩},
        model.Term{either = (left model.Term{literal = model.Literal{string = "b"}})⟨model.Term⟩⟨model.Term⟩}]})
expected: print.model.type
  model.Type{
    list = model.Type{
      either = model.EitherType{
        left = model.Type{literal = model.LiteralType{`string`}},
        right = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}}
```

#### Eithers with complex types

##### either with record on left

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
      either = (left model.Term{
          record = model.Record{
            typeName = testTypes.testTypePersonName,
            fields = [
              model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
              model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        either = model.EitherType{
          left = model.Type{
            variable = testTypes.testTypePersonName},
          right = model.Type{
            variable = model.Name{"t0"}}}}}}
```

##### either with record on right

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
      either = (right model.Term{
          record = model.Record{
            typeName = testTypes.testTypePersonName,
            fields = [
              model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Bob"}}},
              model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Jones"}}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 25:int32}}}}]}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        either = model.EitherType{
          left = model.Type{
            variable = model.Name{"t0"}},
          right = model.Type{
            variable = testTypes.testTypePersonName}}}}}
```

### Optionals

#### Monomorphic optionals

##### nothing

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{optional = none⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{optional = model.Type{variable = model.Name{"t0"}}}}}
```

##### just int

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
    model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}})
expected: print.model.type model.Type{optional = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

##### just string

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
    model.Term{optional = given model.Term{literal = model.Literal{string = "hello"}}})
expected: print.model.type model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
```

##### just boolean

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
    model.Term{optional = given model.Term{literal = model.Literal{boolean = true}}})
expected: print.model.type model.Type{optional = model.Type{literal = model.LiteralType{`boolean`}}}
```

#### Polymorphic optionals

##### optional from lambda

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

##### nothing from lambda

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
        body = model.Term{optional = none⟨model.Term⟩}}})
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
                optional = model.Type{
                  variable = model.Name{"t1"}}}}}}}}}
```

##### conditional optional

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
            parameter = model.Name{"flag"},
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
                          variable = model.Name{"flag"}}}},
                    argument = model.Term{
                      optional = given model.Term{
                          variable = model.Name{"x"}}}}},
                argument = model.Term{
                  optional = none⟨model.Term⟩}}}}}}})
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
                literal = model.LiteralType{
                  `boolean`}},
              codomain = model.Type{
                optional = model.Type{
                  variable = model.Name{"t0"}}}}}}}}}
```

#### Optionals in complex contexts

##### optional in record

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
        typeName = testTypes.testTypeBuddyListAName,
        fields = [
          model.Field{name = model.Name{"head"}, term = model.Term{literal = model.Literal{string = "first"}}},
          model.Field{
            name = model.Name{"tail"},
            term = model.Term{
              optional = given model.Term{
                  record = model.Record{
                    typeName = testTypes.testTypeBuddyListBName,
                    fields = [
                      model.Field{name = model.Name{"head"}, term = model.Term{literal = model.Literal{string = "second"}}},
                      model.Field{name = model.Name{"tail"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}}]}})
expected: print.model.type
  model.Type{
    application = model.ApplicationType{
      function = model.Type{variable = testTypes.testTypeBuddyListAName},
      argument = model.Type{literal = model.LiteralType{`string`}}}}
```

##### optional in let binding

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
            name = model.Name{"maybeValue"},
            term = model.Term{
              optional = given model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"maybeValue"}}}})
expected: print.model.type model.Type{optional = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

#### Nested optionals

##### optional of optional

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
    model.Term{optional = given model.Term{optional = given model.Term{literal = model.Literal{string = "nested"}}}})
expected: print.model.type model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}
```

##### optional of list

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
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}})
expected: print.model.type
  model.Type{optional = model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
```

##### list of optionals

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
        model.Term{optional = given model.Term{literal = model.Literal{string = "a"}}},
        model.Term{optional = none⟨model.Term⟩},
        model.Term{optional = given model.Term{literal = model.Literal{string = "b"}}}]})
expected: print.model.type model.Type{list = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}
```

#### Optionals with complex types

##### optional map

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
          map = map{
            model.Term{literal = model.Literal{string = "key"}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}}}})
expected: print.model.type
  model.Type{
    optional = model.Type{
      map = model.MapType{
        keys = model.Type{literal = model.LiteralType{`string`}},
        values = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}}
```
