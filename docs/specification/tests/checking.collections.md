<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.checking.collections

Generated from the kernel test module `hydra.core.test.checking.collections` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/checking/collections.hydra`), which is the normative source.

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

## Collections

### Lists

#### Lists of literals

##### int list

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

##### string list

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      list = [model.Term{literal = model.Literal{string = "hello"}}, model.Term{literal = model.Literal{string = "world"}}]})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
```

##### single element list

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 42:bigint}}}]})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`bigint`}}}}
```

##### mixed numeric types

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
        model.Term{literal = model.Literal{float = model.FloatValue{float32 = 1.0:float32}}},
        model.Term{literal = model.Literal{float = model.FloatValue{float32 = 2.5:float32}}},
        model.Term{literal = model.Literal{float = model.FloatValue{float32 = 3.14:float32}}}]})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}}
```

#### Empty lists

##### empty list

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{list = []⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{list = model.Type{variable = model.Name{"t0"}}}}}
```

##### pair of empty lists

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{pair = (model.Term{list = []⟨model.Term⟩}, model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"t1"},
          body = model.Type{
            pair = model.PairType{
              first = model.Type{
                list = model.Type{
                  variable = model.Name{"t0"}}},
              second = model.Type{
                list = model.Type{
                  variable = model.Name{"t1"}}}}}}}}}
```

##### empty list in tuple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      pair = (model.Term{list = []⟨model.Term⟩}, model.Term{literal = model.Literal{string = "context"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        pair = model.PairType{
          first = model.Type{
            list = model.Type{
              variable = model.Name{"t0"}}},
          second = model.Type{
            literal = model.LiteralType{
              `string`}}}}}}
```

#### Polymorphic lists

##### list from lambda

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
        body = model.Term{list = [model.Term{variable = model.Name{"x"}}]}}})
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

##### list with repeated var

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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

##### list from two lambdas

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
              list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}}}})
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
                list = model.Type{
                  variable = model.Name{"t0"}}}}}}}}}
```

#### Nested lists

##### list of lists

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
        model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]},
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]})
expected: print.model.type
  model.Type{list = model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
```

##### empty nested lists

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{list = [model.Term{list = []⟨model.Term⟩}, model.Term{list = []⟨model.Term⟩}]})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        list = model.Type{
          list = model.Type{
            variable = model.Name{"t0"}}}}}}
```

##### nested polymorphic

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
          list = [model.Term{list = [model.Term{variable = model.Name{"x"}}]}]}}})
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
              list = model.Type{
                variable = model.Name{"t0"}}}}}}}}
```

#### Lists in complex contexts

##### multiple lists in tuple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
          model.Term{
            list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{
        list = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}},
      second = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}}
```

### Sets

#### Monomorphic sets

##### empty set

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{set = set{}⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{set = model.Type{variable = model.Name{"t0"}}}}}
```

##### int set

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      set = set{
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}})
expected: print.model.type model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

##### string set

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      set = set{
        model.Term{literal = model.Literal{string = "apple"}},
        model.Term{literal = model.Literal{string = "banana"}},
        model.Term{literal = model.Literal{string = "cherry"}}}})
expected: print.model.type model.Type{set = model.Type{literal = model.LiteralType{`string`}}}
```

##### single element set

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{set = set{model.Term{literal = model.Literal{boolean = true}}}})
expected: print.model.type model.Type{set = model.Type{literal = model.LiteralType{`boolean`}}}
```

#### Polymorphic sets

##### set from lambda

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
        body = model.Term{set = set{model.Term{variable = model.Name{"x"}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            set = model.Type{
              variable = model.Name{"t0"}}}}}}}
```

##### set with repeated variable

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
        body = model.Term{set = set{model.Term{variable = model.Name{"x"}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            set = model.Type{
              variable = model.Name{"t0"}}}}}}}
```

##### set from two variables

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
              set = set{
                model.Term{variable = model.Name{"x"}},
                model.Term{variable = model.Name{"y"}}}}}}}})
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
                set = model.Type{
                  variable = model.Name{"t0"}}}}}}}}}
```

#### Sets in complex contexts

##### set in tuple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
            set = set{
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}},
          model.Term{literal = model.Literal{string = "context"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{
        set = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

##### set in let binding

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
            name = model.Name{"numbers"},
            term = model.Term{
              set = set{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"numbers"}}}})
expected: print.model.type model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

#### Nested sets

##### set of lists

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      set = set{
        model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]},
        model.Term{
          list = [model.Term{literal = model.Literal{string = "c"}}, model.Term{literal = model.Literal{string = "d"}}]}}})
expected: print.model.type model.Type{set = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}
```

##### set of tuples

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      set = set{
        model.Term{
          pair = (
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩},
        model.Term{
          pair = (
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.type
  model.Type{
    set = model.Type{
      pair = model.PairType{
        first = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        second = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}}
```

##### set of sets

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{set = set{model.Term{set = set{model.Term{literal = model.Literal{string = "nested"}}}}}})
expected: print.model.type model.Type{set = model.Type{set = model.Type{literal = model.LiteralType{`string`}}}}
```

#### Sets with complex types

##### set of records

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      set = set{
        model.Term{
          record = model.Record{
            typeName = testTypes.testTypePersonName,
            fields = [
              model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
              model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}}})
expected: print.model.type model.Type{set = model.Type{variable = testTypes.testTypePersonName}}
```

##### set of optionals

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      set = set{
        model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}},
        model.Term{optional = none⟨model.Term⟩}}})
expected: print.model.type
  model.Type{set = model.Type{optional = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
```

##### set of maps

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      set = set{
        model.Term{
          map = map{
            model.Term{literal = model.Literal{string = "key"}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}}}}})
expected: print.model.type
  model.Type{
    set = model.Type{
      map = model.MapType{
        keys = model.Type{literal = model.LiteralType{`string`}},
        values = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}}
```

### Maps

#### Monomorphic maps

##### empty map

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). print.model.type
      (scoping.typeSchemeToFType
        (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{map = map{}⟨model.Term⟩⟨model.Term⟩})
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

##### int to string map

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      map = map{
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{string = "one"}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{string = "two"}}}})
expected: print.model.type
  model.Type{
    map = model.MapType{
      keys = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
      values = model.Type{literal = model.LiteralType{`string`}}}}
```

##### string to int map

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      map = map{
        model.Term{literal = model.Literal{string = "a"}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        model.Term{literal = model.Literal{string = "b"}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}})
expected: print.model.type
  model.Type{
    map = model.MapType{
      keys = model.Type{literal = model.LiteralType{`string`}},
      values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
```

##### single entry map

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      map = map{
        model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 42:bigint}}} = model.Term{literal = model.Literal{boolean = true}}}})
expected: print.model.type
  model.Type{
    map = model.MapType{
      keys = model.Type{literal = model.LiteralType{integer = model.IntegerType{`bigint`}}},
      values = model.Type{literal = model.LiteralType{`boolean`}}}}
```

#### Polymorphic maps

##### map from lambda keys

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
          map = map{
            model.Term{variable = model.Name{"k"}} = model.Term{literal = model.Literal{string = "value"}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            map = model.MapType{
              keys = model.Type{
                variable = model.Name{"t0"}},
              values = model.Type{
                literal = model.LiteralType{
                  `string`}}}}}}}}
```

##### map from lambda values

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
        parameter = model.Name{"v"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          map = map{
            model.Term{literal = model.Literal{string = "key"}} = model.Term{variable = model.Name{"v"}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            map = model.MapType{
              keys = model.Type{
                literal = model.LiteralType{
                  `string`}},
              values = model.Type{
                variable = model.Name{"t0"}}}}}}}}
```

##### map from lambda both

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
              map = map{
                model.Term{variable = model.Name{"k"}} = model.Term{variable = model.Name{"v"}}}}}}}})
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

##### map with repeated variables

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
          map = map{
            model.Term{variable = model.Name{"x"}} = model.Term{variable = model.Name{"x"}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t0"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"t0"}},
          codomain = model.Type{
            map = model.MapType{
              keys = model.Type{
                variable = model.Name{"t0"}},
              values = model.Type{
                variable = model.Name{"t0"}}}}}}}}
```

#### Maps in complex contexts

##### map in tuple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
            map = map{
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{string = "one"}}}},
          model.Term{literal = model.Literal{string = "context"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{
        map = model.MapType{
          keys = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}},
          values = model.Type{
            literal = model.LiteralType{
              `string`}}}},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

##### nested maps

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      map = map{
        model.Term{literal = model.Literal{string = "outer"}} = model.Term{
          map = map{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{boolean = true}}}}}})
expected: print.model.type
  model.Type{
    map = model.MapType{
      keys = model.Type{literal = model.LiteralType{`string`}},
      values = model.Type{
        map = model.MapType{
          keys = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}},
          values = model.Type{
            literal = model.LiteralType{
              `boolean`}}}}}}
```

##### map in let binding

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
            name = model.Name{"lookup"},
            term = model.Term{
              map = map{
                model.Term{literal = model.Literal{string = "key1"}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 100:int32}}},
                model.Term{literal = model.Literal{string = "key2"}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 200:int32}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"lookup"}}}})
expected: print.model.type
  model.Type{
    map = model.MapType{
      keys = model.Type{literal = model.LiteralType{`string`}},
      values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
```

#### Maps with complex types

##### map of records

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      map = map{
        model.Term{literal = model.Literal{string = "person1"}} = model.Term{
          record = model.Record{
            typeName = testTypes.testTypePersonName,
            fields = [
              model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
              model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 25:int32}}}}]}}}})
expected: print.model.type
  model.Type{
    map = model.MapType{
      keys = model.Type{literal = model.LiteralType{`string`}},
      values = model.Type{variable = testTypes.testTypePersonName}}}
```

##### map of lists

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      map = map{
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{
          list = [model.Term{literal = model.Literal{string = "c"}}, model.Term{literal = model.Literal{string = "d"}}]}}})
expected: print.model.type
  model.Type{
    map = model.MapType{
      keys = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
      values = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}}
```

##### map of tuples

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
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
      map = map{
        model.Term{literal = model.Literal{string = "coords"}} = model.Term{
          pair = (
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.type
  model.Type{
    map = model.MapType{
      keys = model.Type{literal = model.LiteralType{`string`}},
      values = model.Type{
        pair = model.PairType{
          first = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}},
          second = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}}}
```
