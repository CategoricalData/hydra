<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.inference.idempotence

Generated from the kernel test module `hydra.core.test.inference.idempotence` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/inference/idempotence.hydra`), which is the normative source.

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

## Idempotence

### Lambdas

#### #1: identity

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
      (λe:hydra.core.errors.Error. strings.concat2
          "INFERENCE ERROR (pass 2): "
          "failed")
      (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
          [
            print.model.term
              (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
            " :: ",
            print.model.typeScheme
              (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
      (inference.inferTypeOf
        testGraph.testContext
        testGraph.testGraph
        (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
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
expected: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
      [
        print.model.term
          (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
        " :: ",
        print.model.typeScheme
          (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{variable = model.Name{"x"}}}})
```

#### #2: nested lambdas

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
      (λe:hydra.core.errors.Error. strings.concat2
          "INFERENCE ERROR (pass 2): "
          "failed")
      (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
          [
            print.model.term
              (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
            " :: ",
            print.model.typeScheme
              (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
      (inference.inferTypeOf
        testGraph.testContext
        testGraph.testGraph
        (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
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
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.add"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}},
                argument = model.Term{
                  variable = model.Name{"y"}}}}}}}})
expected: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
      [
        print.model.term
          (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
        " :: ",
        print.model.typeScheme
          (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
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
                      variable = model.Name{"hydra.core.lib.math.add"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}},
                argument = model.Term{
                  variable = model.Name{"y"}}}}}}}})
```

#### #3: shadowing

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
      (λe:hydra.core.errors.Error. strings.concat2
          "INFERENCE ERROR (pass 2): "
          "failed")
      (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
          [
            print.model.term
              (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
            " :: ",
            print.model.typeScheme
              (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
      (inference.inferTypeOf
        testGraph.testContext
        testGraph.testGraph
        (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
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
                      int32 = 42:int32}}}}}}}}})
expected: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
      [
        print.model.term
          (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
        " :: ",
        print.model.typeScheme
          (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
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
                      variable = model.Name{"x"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}}}}}})
```

### Let terms

#### #1: let-polymorphism

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
      (λe:hydra.core.errors.Error. strings.concat2
          "INFERENCE ERROR (pass 2): "
          "failed")
      (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
          [
            print.model.term
              (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
            " :: ",
            print.model.typeScheme
              (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
      (inference.inferTypeOf
        testGraph.testContext
        testGraph.testGraph
        (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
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
                  argument = model.Term{literal = model.Literal{string = "foo"}}}})⟨model.Term⟩⟨model.Term⟩}}})
expected: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
      [
        print.model.term
          (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
        " :: ",
        print.model.typeScheme
          (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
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
                  argument = model.Term{literal = model.Literal{string = "foo"}}}})⟨model.Term⟩⟨model.Term⟩}}})
```

#### #2: nested let-polymorphism

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
      (λe:hydra.core.errors.Error. strings.concat2
          "INFERENCE ERROR (pass 2): "
          "failed")
      (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
          [
            print.model.term
              (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
            " :: ",
            print.model.typeScheme
              (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
      (inference.inferTypeOf
        testGraph.testContext
        testGraph.testGraph
        (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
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
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"foo"},
                term = model.Term{
                  application = model.Application{
                    function = model.Term{variable = model.Name{"sng"}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 42:int32}}}}},
                typeScheme = none⟨model.TypeScheme⟩},
              model.Binding{
                name = model.Name{"bar"},
                term = model.Term{
                  application = model.Application{
                    function = model.Term{variable = model.Name{"sng"}},
                    argument = model.Term{
                      literal = model.Literal{
                        string = "bar"}}}},
                typeScheme = none⟨model.TypeScheme⟩},
              model.Binding{
                name = model.Name{"quux"},
                term = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"sng"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              pair = (
                  model.Term{variable = model.Name{"foo"}},
                  model.Term{
                    pair = (
                        model.Term{variable = model.Name{"bar"}},
                        model.Term{
                          application = model.Application{
                            function = model.Term{variable = model.Name{"quux"}},
                            argument = model.Term{list = []⟨model.Term⟩}}})⟨model.Term⟩⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩}}}}})
expected: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
      [
        print.model.term
          (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
        " :: ",
        print.model.typeScheme
          (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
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
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"foo"},
                term = model.Term{
                  application = model.Application{
                    function = model.Term{variable = model.Name{"sng"}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 42:int32}}}}},
                typeScheme = none⟨model.TypeScheme⟩},
              model.Binding{
                name = model.Name{"bar"},
                term = model.Term{
                  application = model.Application{
                    function = model.Term{variable = model.Name{"sng"}},
                    argument = model.Term{
                      literal = model.Literal{
                        string = "bar"}}}},
                typeScheme = none⟨model.TypeScheme⟩},
              model.Binding{
                name = model.Name{"quux"},
                term = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"sng"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              pair = (
                  model.Term{variable = model.Name{"foo"}},
                  model.Term{
                    pair = (
                        model.Term{variable = model.Name{"bar"}},
                        model.Term{
                          application = model.Application{
                            function = model.Term{variable = model.Name{"quux"}},
                            argument = model.Term{list = []⟨model.Term⟩}}})⟨model.Term⟩⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩}}}}})
```

#### #3: recursive let

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
      (λe:hydra.core.errors.Error. strings.concat2
          "INFERENCE ERROR (pass 2): "
          "failed")
      (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
          [
            print.model.term
              (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
            " :: ",
            print.model.typeScheme
              (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
      (inference.inferTypeOf
        testGraph.testContext
        testGraph.testGraph
        (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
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
expected: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
      [
        print.model.term
          (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
        " :: ",
        print.model.typeScheme
          (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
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
```

### Primitives

#### #1: polymorphic primitive, bare

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
      (λe:hydra.core.errors.Error. strings.concat2
          "INFERENCE ERROR (pass 2): "
          "failed")
      (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
          [
            print.model.term
              (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
            " :: ",
            print.model.typeScheme
              (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
      (inference.inferTypeOf
        testGraph.testContext
        testGraph.testGraph
        (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{variable = model.Name{"hydra.core.lib.lists.concat"}})
expected: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
      [
        print.model.term
          (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
        " :: ",
        print.model.typeScheme
          (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{variable = model.Name{"hydra.core.lib.lists.concat"}})
```

#### #2: polymorphic primitive, applied

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
      (λe:hydra.core.errors.Error. strings.concat2
          "INFERENCE ERROR (pass 2): "
          "failed")
      (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
          [
            print.model.term
              (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
            " :: ",
            print.model.typeScheme
              (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
      (inference.inferTypeOf
        testGraph.testContext
        testGraph.testGraph
        (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"lists"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.length"}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.concat"}},
                argument = model.Term{
                  variable = model.Name{"lists"}}}}}}}})
expected: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
      [
        print.model.term
          (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
        " :: ",
        print.model.typeScheme
          (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"lists"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.length"}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.lists.concat"}},
                argument = model.Term{
                  variable = model.Name{"lists"}}}}}}}})
```

#### #3: phantom type variable

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
      (λe:hydra.core.errors.Error. strings.concat2
          "INFERENCE ERROR (pass 2): "
          "failed")
      (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
          [
            print.model.term
              (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
            " :: ",
            print.model.typeScheme
              (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
      (inference.inferTypeOf
        testGraph.testContext
        testGraph.testGraph
        (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.eithers.isLeft"}},
        argument = model.Term{
          either = (left model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩}}})
expected: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
      [
        print.model.term
          (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
        " :: ",
        print.model.typeScheme
          (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.eithers.isLeft"}},
        argument = model.Term{
          either = (left model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩}}})
```

#### #4: conditional over polymorphic branches

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
      (λe:hydra.core.errors.Error. strings.concat2
          "INFERENCE ERROR (pass 2): "
          "failed")
      (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
          [
            print.model.term
              (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
            " :: ",
            print.model.typeScheme
              (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
                (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
      (inference.inferTypeOf
        testGraph.testContext
        testGraph.testGraph
        (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
          (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩
            result))))
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"b"},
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
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                            argument = model.Term{
                              variable = model.Name{"b"}}}},
                        argument = model.Term{
                          list = [model.Term{variable = model.Name{"x"}}]}}},
                    argument = model.Term{
                      list = [model.Term{variable = model.Name{"y"}}]}}}}}}}}})
expected: eithers.either⟨hydra.core.errors.Error⟩⟨((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext)⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "INFERENCE ERROR (pass 1): " "failed")
  (λresult:((model.Term, model.TypeScheme), hydra.core.typing.InferenceContext). strings.concat
      [
        print.model.term
          (pairs.first⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result)),
        " :: ",
        print.model.typeScheme
          (pairs.second⟨model.Term⟩⟨model.TypeScheme⟩
            (pairs.first⟨(model.Term, model.TypeScheme)⟩⟨hydra.core.typing.InferenceContext⟩ result))])
  (inference.inferTypeOf
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"b"},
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
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                            argument = model.Term{
                              variable = model.Name{"b"}}}},
                        argument = model.Term{
                          list = [model.Term{variable = model.Name{"x"}}]}}},
                    argument = model.Term{
                      list = [model.Term{variable = model.Name{"y"}}]}}}}}}}}})
```
