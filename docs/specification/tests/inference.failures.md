<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.inference.failures

Generated from the kernel test module `hydra.core.test.inference.failures` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/inference/failures.hydra`), which is the normative source.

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

## Expected failures

### Undefined variable

#### Basic unbound variables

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
  (inference.inferTypeOf testGraph.testContext testGraph.testGraph model.Term{variable = model.Name{"x"}})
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
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{variable = model.Name{"y"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"y"}}}})
expected: "FAIL"
```

#### Unbound in let expressions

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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{variable = model.Name{"y"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{variable = model.Name{"y"}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"z"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{variable = model.Name{"z"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}})⟨model.Term⟩⟨model.Term⟩}}})
expected: "FAIL"
```

#### Shadowing scope errors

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
            body = model.Term{variable = model.Name{"z"}}}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"y"},
                term = model.Term{variable = model.Name{"x"}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{variable = model.Name{"z"}}}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"z"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
expected: "FAIL"
```

### Unification failure

#### Basic type mismatches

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
              variable = model.Name{"hydra.core.lib.math.add"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "foo"}}}})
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
      list = [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
        model.Term{literal = model.Literal{string = "foo"}}]})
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
      list = [
        model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]},
        model.Term{literal = model.Literal{string = "foo"}}]})
expected: "FAIL"
```

##### #4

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
          pair = (
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
              model.Term{literal = model.Literal{string = "foo"}})⟨model.Term⟩⟨model.Term⟩},
        argument = model.Term{literal = model.Literal{string = "bar"}}}})
expected: "FAIL"
```

#### Collection type mismatches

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
              variable = model.Name{"hydra.core.lib.lists.cons"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "not a list"}}}})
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
      list = [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
        model.Term{list = [model.Term{literal = model.Literal{string = "foo"}}]}]})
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
          pair = (
              model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]},
              model.Term{list = [model.Term{literal = model.Literal{string = "foo"}}]})⟨model.Term⟩⟨model.Term⟩},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 137:int32}}}}})
expected: "FAIL"
```

##### #4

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
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.concat"}},
        argument = model.Term{
          list = [
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]},
            model.Term{list = [model.Term{literal = model.Literal{string = "foo"}}]}]}}})
expected: "FAIL"
```

#### Conditional type mismatches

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
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                argument = model.Term{
                  literal = model.Literal{
                    boolean = true}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "foo"}}}})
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
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                argument = model.Term{
                  literal = model.Literal{
                    boolean = true}}}},
            argument = model.Term{
              list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}}},
        argument = model.Term{literal = model.Literal{string = "foo"}}}})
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
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                argument = model.Term{
                  literal = model.Literal{
                    boolean = true}}}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: "FAIL"
```

#### Polymorphic instantiation conflicts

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
          list = [
            model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"f"}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}},
            model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"f"}},
                argument = model.Term{literal = model.Literal{string = "foo"}}}}]}}})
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
          application = model.Application{
            function = model.Term{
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
                      argument = model.Term{literal = model.Literal{string = "foo"}}}})⟨model.Term⟩⟨model.Term⟩},
            argument = model.Term{
              literal = model.Literal{
                boolean = true}}}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"cons"},
            term = model.Term{variable = model.Name{"hydra.core.lib.lists.cons"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          list = [
            model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"cons"}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}},
            model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"cons"}},
                argument = model.Term{literal = model.Literal{string = "foo"}}}}]}}})
expected: "FAIL"
```

### Invalid application

#### Non-function application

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
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 137:int32}}}}})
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
        function = model.Term{literal = model.Literal{string = "foo"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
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
        function = model.Term{literal = model.Literal{boolean = true}},
        argument = model.Term{literal = model.Literal{boolean = false}}}})
expected: "FAIL"
```

##### #4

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
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.14:float64}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: "FAIL"
```

#### Collection application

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
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]},
        argument = model.Term{literal = model.Literal{string = "bar"}}}})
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
          pair = (
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
              model.Term{literal = model.Literal{string = "foo"}})⟨model.Term⟩⟨model.Term⟩},
        argument = model.Term{literal = model.Literal{boolean = true}}}})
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
        function = model.Term{list = []⟨model.Term⟩},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: "FAIL"
```

##### #4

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
          pair = (
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
              model.Term{
                pair = (
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}})⟨model.Term⟩⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩},
        argument = model.Term{literal = model.Literal{string = "index"}}}})
expected: "FAIL"
```

#### Primitive misapplication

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
        function = model.Term{variable = model.Name{"hydra.core.lib.maps.empty"}},
        argument = model.Term{literal = model.Literal{string = "foo"}}}})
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
        function = model.Term{variable = model.Name{"hydra.core.lib.sets.empty"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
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
        function = model.Term{optional = none⟨model.Term⟩},
        argument = model.Term{literal = model.Literal{string = "value"}}}})
expected: "FAIL"
```

##### #4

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
        function = model.Term{list = []⟨model.Term⟩},
        argument = model.Term{literal = model.Literal{boolean = true}}}})
expected: "FAIL"
```

### Self-application

#### Direct self-application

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
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"x"}},
            argument = model.Term{
              variable = model.Name{"x"}}}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"f"}},
                argument = model.Term{variable = model.Name{"f"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: "FAIL"
```

#### Indirect self-application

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
                      variable = model.Name{"f"}}}}}},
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
                      variable = model.Name{"y"}},
                    argument = model.Term{
                      variable = model.Name{"y"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"a"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"b"}},
                argument = model.Term{variable = model.Name{"a"}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"b"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"x"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"a"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"cycle"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"f"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"f"}},
                    argument = model.Term{
                      variable = model.Name{"cycle"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"cycle"}},
            argument = model.Term{
              variable = model.Name{"cycle"}}}}}})
expected: "FAIL"
```

### Arity mismatch

#### Too many arguments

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
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 137:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 999:int32}}}}})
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
              application = model.Application{
                function = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"y"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          variable = model.Name{"x"}}}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}},
            argument = model.Term{
              literal = model.Literal{
                string = "foo"}}}},
        argument = model.Term{literal = model.Literal{boolean = true}}}})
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
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.cons"}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}},
            argument = model.Term{
              list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 137:int32}}}]}}},
        argument = model.Term{literal = model.Literal{string = "extra"}}}})
expected: "FAIL"
```

#### Wrong argument types with extra args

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
              variable = model.Name{"hydra.core.lib.strings.length"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "extra"}}}})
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
              variable = model.Name{"hydra.core.lib.logic.not"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{literal = model.Literal{boolean = true}}}})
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
              application = model.Application{
                function = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 42:int32}}}}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "arg"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 137:int32}}}}},
        argument = model.Term{literal = model.Literal{boolean = true}}}})
expected: "FAIL"
```

### Recursive type construction

#### Direct recursive types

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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{list = [model.Term{variable = model.Name{"x"}}]},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{
              pair = (
                  model.Term{variable = model.Name{"x"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{
              pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
expected: "FAIL"
```

#### Recursive function types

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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"f"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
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
                          variable = model.Name{"f"}},
                        argument = model.Term{
                          variable = model.Name{"f"}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  list = [model.Term{variable = model.Name{"f"}}]}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: "FAIL"
```

#### Mutually recursive types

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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{list = [model.Term{variable = model.Name{"y"}}]},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{
              pair = (
                  model.Term{variable = model.Name{"x"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"a"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"b"}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"b"},
            term = model.Term{variable = model.Name{"a"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"a"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{list = [model.Term{variable = model.Name{"g"}}]},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"g"},
            term = model.Term{
              pair = (model.Term{variable = model.Name{"f"}}, model.Term{variable = model.Name{"f"}})⟨model.Term⟩⟨model.Term⟩},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: "FAIL"
```

### Occur check failures

#### Function occur checks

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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"g"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"h"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"g"}},
                        argument = model.Term{
                          variable = model.Name{"g"}}}},
                    argument = model.Term{
                      variable = model.Name{"h"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"g"}}}})
expected: "FAIL"
```

#### Mutual occur checks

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
                      variable = model.Name{"f"}}}}}},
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
                      variable = model.Name{"f"}},
                    argument = model.Term{
                      variable = model.Name{"g"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"a"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"b"}},
                        argument = model.Term{
                          variable = model.Name{"a"}}}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"b"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"a"}},
                    argument = model.Term{
                      variable = model.Name{"b"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"a"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"cycle1"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"cycle2"}},
                argument = model.Term{
                  variable = model.Name{"cycle1"}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"cycle2"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"cycle1"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"cycle1"}}}})
expected: "FAIL"
```

#### Complex occur checks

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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"omega"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"x"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      variable = model.Name{"omega"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"omega"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"loop"},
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
                              variable = model.Name{"loop"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"x"}},
                                argument = model.Term{
                                  variable = model.Name{"loop"}}}}}},
                        argument = model.Term{
                          variable = model.Name{"y"}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"loop"}}}})
expected: "FAIL"
```

### Type constructor misuse

#### List constructor errors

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
              variable = model.Name{"hydra.core.lib.lists.cons"}},
            argument = model.Term{
              list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 137:int32}}}}})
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
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.length"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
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
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.head"}},
        argument = model.Term{literal = model.Literal{string = "not a list"}}}})
expected: "FAIL"
```

##### #4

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
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.tail"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: "FAIL"
```

#### String constructor errors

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
          variable = model.Name{"hydra.core.lib.strings.length"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "foo"}}]}}})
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
          variable = model.Name{"hydra.core.lib.strings.concat"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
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
          variable = model.Name{"hydra.core.lib.strings.fromList"}},
        argument = model.Term{literal = model.Literal{string = "not a list"}}}})
expected: "FAIL"
```

##### #4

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
          variable = model.Name{"hydra.core.lib.strings.toList"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: "FAIL"
```

#### Math constructor errors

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
              variable = model.Name{"hydra.core.lib.math.add"}},
            argument = model.Term{
              list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 137:int32}}}}})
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
              variable = model.Name{"hydra.core.lib.math.sub"}},
            argument = model.Term{
              literal = model.Literal{
                string = "not a number"}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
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
              variable = model.Name{"hydra.core.lib.math.mul"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "not a number"}}}})
expected: "FAIL"
```

##### #4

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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                boolean = true}}}},
        argument = model.Term{literal = model.Literal{boolean = false}}}})
expected: "FAIL"
```

### Polymorphism violations

#### Identity function violations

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
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"id"}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 42:int32}}}}}}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"id"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "foo"}}}}}}}})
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
          list = [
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
                argument = model.Term{literal = model.Literal{string = "foo"}}}}]}}})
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
          application = model.Application{
            function = model.Term{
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
                      argument = model.Term{literal = model.Literal{string = "foo"}}}})⟨model.Term⟩⟨model.Term⟩},
            argument = model.Term{
              literal = model.Literal{
                boolean = true}}}}}})
expected: "FAIL"
```

#### Constrained polymorphism violations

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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  list = [
                    model.Term{variable = model.Name{"x"}},
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"f"}},
            argument = model.Term{
              literal = model.Literal{
                string = "foo"}}}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"g"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  pair = (model.Term{variable = model.Name{"x"}}, model.Term{literal = model.Literal{string = "constant"}})⟨model.Term⟩⟨model.Term⟩}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.pairs.first"}},
                    argument = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"g"}},
                        argument = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 42:int32}}}}}}}}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.pairs.first"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"g"}},
                    argument = model.Term{
                      literal = model.Literal{
                        string = "bad"}}}}}}}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"h"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.lists.cons"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}]}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"h"}},
            argument = model.Term{
              literal = model.Literal{
                string = "incompatible"}}}}}})
expected: "FAIL"
```

#### Higher-order polymorphism violations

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
      lambda = model.Lambda{
        parameter = model.Name{"f"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          pair = (
              model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"f"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}},
              model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"f"}},
                  argument = model.Term{literal = model.Literal{string = "foo"}}}})⟨model.Term⟩⟨model.Term⟩}}})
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
        parameter = model.Name{"g"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          list = [
            model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"g"}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}}}},
            model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"g"}},
                argument = model.Term{literal = model.Literal{string = "bad"}}}}]}}})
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
      lambda = model.Lambda{
        parameter = model.Name{"h"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"h"}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 42:int32}}}}}}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"h"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "error"}}}}}}}})
expected: "FAIL"
```

#### Rigid type variables (#924)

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
      typeLambda = model.TypeLambda{
        parameter = model.Name{"t"},
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = given model.Type{
                variable = model.Name{"t"}},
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
      typeLambda = model.TypeLambda{
        parameter = model.Name{"t"},
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = given model.Type{
                variable = model.Name{"t"}},
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.lists.cons"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}},
                argument = model.Term{
                  list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}}}}}})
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
      typeLambda = model.TypeLambda{
        parameter = model.Name{"s"},
        body = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"t"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = given model.Type{
                    variable = model.Name{"s"}},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"y"},
                    domain = given model.Type{
                        variable = model.Name{"t"}},
                    body = model.Term{
                      list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}}}}}}}})
expected: "FAIL"
```

### Let binding type mismatches

#### Application type mismatches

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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"x"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "foo"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"y"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{literal = model.Literal{string = "result"}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"g"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"f"}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 42:int32}}}}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "extra"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"g"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"num"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"bad"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"num"}},
                argument = model.Term{variable = model.Name{"num"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"bad"}}}})
expected: "FAIL"
```

#### Collection type mismatches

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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"list1"},
            term = model.Term{
              list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"list2"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.lists.cons"}},
                    argument = model.Term{
                      literal = model.Literal{
                        string = "foo"}}}},
                argument = model.Term{variable = model.Name{"list1"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"list2"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"nums"},
            term = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"mixed"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.lists.cons"}},
                    argument = model.Term{
                      literal = model.Literal{
                        string = "bad"}}}},
                argument = model.Term{variable = model.Name{"nums"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"mixed"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"pair1"},
            term = model.Term{
              pair = (
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                  model.Term{literal = model.Literal{string = "foo"}})⟨model.Term⟩⟨model.Term⟩},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"pair2"},
            term = model.Term{
              pair = (model.Term{literal = model.Literal{string = "bar"}}, model.Term{variable = model.Name{"pair1"}})⟨model.Term⟩⟨model.Term⟩},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.pairs.first"}},
                    argument = model.Term{
                      variable = model.Name{"pair2"}}}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}}}})
expected: "FAIL"
```

#### Function binding mismatches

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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"add"},
            term = model.Term{variable = model.Name{"hydra.core.lib.math.add"}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"badCall"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"add"}},
                    argument = model.Term{
                      literal = model.Literal{
                        string = "not a number"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"badCall"}}}})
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
                      variable = model.Name{"x"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"g"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"f"}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"bad"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"g"}},
                    argument = model.Term{
                      literal = model.Literal{
                        string = "foo"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    boolean = true}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"bad"}}}})
expected: "FAIL"
```

### Constraint solver edge cases

#### Complex constraint propagation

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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"complex"},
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
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"f"}},
                                argument = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"g"}},
                                    argument = model.Term{
                                      variable = model.Name{"x"}}}}}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"g"}},
                                argument = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"f"}},
                                    argument = model.Term{
                                      variable = model.Name{"x"}}}}}}}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"bad"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"complex"}},
                    argument = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"a"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 42:int32}}}}}}},
                argument = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"b"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        string = "foo"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"bad"}}}})
expected: "FAIL"
```

#### Fixed point combinators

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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"fix"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"f"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"f"}},
                    argument = model.Term{
                      variable = model.Name{"f"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"bad"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"fix"}},
                argument = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"x"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"bad"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"f"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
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
                                  variable = model.Name{"x"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}}}}}},
                    argument = model.Term{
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
                                  variable = model.Name{"x"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}}}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"bad"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"y"}},
                argument = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"rec"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"n"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"rec"}},
                            argument = model.Term{
                              variable = model.Name{"rec"}}}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"bad"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"omega"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"x"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"bad"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"omega"}},
                argument = model.Term{variable = model.Name{"omega"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"bad"}}}})
expected: "FAIL"
```

#### Constraint cycles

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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"a"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"b"}},
                        argument = model.Term{
                          variable = model.Name{"c"}}}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"b"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"c"}},
                        argument = model.Term{
                          variable = model.Name{"a"}}}},
                    argument = model.Term{
                      variable = model.Name{"y"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"c"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"z"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"a"}},
                        argument = model.Term{
                          variable = model.Name{"b"}}}},
                    argument = model.Term{
                      variable = model.Name{"z"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"a"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"circular"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"f"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"f"}},
                        argument = model.Term{
                          variable = model.Name{"circular"}}}},
                    argument = model.Term{
                      variable = model.Name{"f"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"circular"}},
            argument = model.Term{
              variable = model.Name{"circular"}}}}}})
expected: "FAIL"
```

### Primitive function type errors

#### Logic primitive errors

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
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}},
            argument = model.Term{
              literal = model.Literal{
                boolean = true}}}},
        argument = model.Term{literal = model.Literal{boolean = false}}}})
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
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                argument = model.Term{
                  literal = model.Literal{
                    boolean = true}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{literal = model.Literal{boolean = false}}}})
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
              variable = model.Name{"hydra.core.lib.logic.and"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{literal = model.Literal{boolean = true}}}})
expected: "FAIL"
```

##### #4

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
              variable = model.Name{"hydra.core.lib.logic.or"}},
            argument = model.Term{
              literal = model.Literal{
                boolean = true}}}},
        argument = model.Term{literal = model.Literal{string = "not boolean"}}}})
expected: "FAIL"
```

#### Collection primitive errors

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
              variable = model.Name{"hydra.core.lib.maps.lookup"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "not a map"}}}})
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
              variable = model.Name{"hydra.core.lib.sets.member"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}}})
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
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.head"}},
        argument = model.Term{literal = model.Literal{string = "not a list"}}}})
expected: "FAIL"
```

##### #4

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
              variable = model.Name{"hydra.core.lib.optionals.withDefault"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "not optional"}}}})
expected: "FAIL"
```

#### Math primitive errors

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
              variable = model.Name{"hydra.core.lib.math.add"}},
            argument = model.Term{
              literal = model.Literal{
                string = "not a number"}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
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
              variable = model.Name{"hydra.core.lib.math.add"}},
            argument = model.Term{
              literal = model.Literal{
                boolean = true}}}},
        argument = model.Term{literal = model.Literal{boolean = false}}}})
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
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 2:int32}}}}})
expected: "FAIL"
```

##### #4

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
              variable = model.Name{"hydra.core.lib.math.mod"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "not a number"}}}})
expected: "FAIL"
```

#### Constraint discharge coverage (#317/#648)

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
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 6:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.divide"}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 6:int32}}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 3:int32}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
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
              typeApplication = model.TypeApplicationTerm{
                body = model.Term{
                  variable = model.Name{"hydra.core.lib.math.divide"}},
                type = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 6:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: "FAIL"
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
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.divide"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 6.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 3.0:float64}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}},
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.divide"}},
                    argument = model.Term{
                      literal = model.Literal{
                        float = model.FloatValue{
                          float64 = 6.0:float64}}}}},
                argument = model.Term{
                  literal = model.Literal{
                    float = model.FloatValue{
                      float64 = 3.0:float64}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

### Complex constraint failures

#### Multi-level constraint conflicts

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
                      pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}})⟨model.Term⟩⟨model.Term⟩}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"g"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"a"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"f"}},
                        argument = model.Term{
                          variable = model.Name{"a"}}}},
                    argument = model.Term{
                      variable = model.Name{"a"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"h"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"g"}},
                argument = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"z"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"z"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"h"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"weird"},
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
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"f"}},
                            argument = model.Term{
                              variable = model.Name{"x"}}}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"bad"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"weird"}},
                argument = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"y"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      pair = (
                          model.Term{variable = model.Name{"y"}},
                          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"bad"}}}})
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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"nested"},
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
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"f"}},
                                    argument = model.Term{
                                      application = model.Application{
                                        function = model.Term{
                                          variable = model.Name{"g"}},
                                        argument = model.Term{
                                          variable = model.Name{"x"}}}}}}}}}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"int_f"},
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
            name = model.Name{"str_g"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"s"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.strings.concat"}},
                    argument = model.Term{
                      list = [model.Term{variable = model.Name{"s"}}, model.Term{literal = model.Literal{string = "!"}}]}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"bad"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"nested"}},
                    argument = model.Term{
                      variable = model.Name{"int_f"}}}},
                argument = model.Term{variable = model.Name{"str_g"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"bad"}}}})
expected: "FAIL"
```

#### Function composition failures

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
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"triple"},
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
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"f"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"f"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}}}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"increment"},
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
            name = model.Name{"stringify"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"s"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.strings.concat"}},
                    argument = model.Term{
                      list = [model.Term{variable = model.Name{"s"}}, model.Term{literal = model.Literal{string = "!"}}]}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"bad"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"triple"}},
                    argument = model.Term{
                      variable = model.Name{"increment"}}}},
                argument = model.Term{
                  variable = model.Name{"stringify"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"bad"}}}})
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
            name = model.Name{"reverse_compose"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"g"},
                domain = none⟨model.Type⟩,
                body = model.Term{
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
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"g"}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}}}}}}}}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"increment"},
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
            name = model.Name{"bad"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"compose"}},
                        argument = model.Term{
                          variable = model.Name{"reverse_compose"}}}},
                    argument = model.Term{
                      variable = model.Name{"increment"}}}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.strings.length"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"bad"}}}})
expected: "FAIL"
```
