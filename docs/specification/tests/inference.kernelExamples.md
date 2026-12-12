<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.inference.kernelExamples

Generated from the kernel test module `hydra.core.test.inference.kernelExamples` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/inference/kernelExamples.hydra`), which is the normative source.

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

## Examples from the Hydra kernel

### Nested let

#### hydra.core.formatting.mapFirstLetter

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
        parameter = model.Name{"mapping"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"s"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"list"},
                    term = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.strings.toList"}},
                        argument = model.Term{variable = model.Name{"s"}}}},
                    typeScheme = none⟨model.TypeScheme⟩},
                  model.Binding{
                    name = model.Name{"firstLetter"},
                    term = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"mapping"}},
                        argument = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.strings.fromList"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.optionals.givens"}},
                                argument = model.Term{
                                  list = [
                                    model.Term{
                                      application = model.Application{
                                        function = model.Term{variable = model.Name{"hydra.core.lib.lists.head"}},
                                        argument = model.Term{variable = model.Name{"list"}}}}]}}}}}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.strings.isEmpty"}},
                                argument = model.Term{
                                  variable = model.Name{"s"}}}}}},
                        argument = model.Term{
                          variable = model.Name{"s"}}}},
                    argument = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.strings.concat2"}},
                            argument = model.Term{
                              variable = model.Name{"firstLetter"}}}},
                        argument = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.strings.fromList"}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.lists.drop"}},
                                    argument = model.Term{
                                      literal = model.Literal{
                                        integer = model.IntegerValue{
                                          int32 = 1:int32}}}}},
                                argument = model.Term{
                                  variable = model.Name{"list"}}}}}}}}}}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                `string`}},
            codomain = model.Type{
              literal = model.LiteralType{
                `string`}}}},
        codomain = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                `string`}},
            codomain = model.Type{
              literal = model.LiteralType{
                `string`}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Recursive let with pair return (ifElse)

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
        parameter = model.Name{"input"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"go"},
                term = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"depth"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"subst"},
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
                                      application = model.Application{
                                        function = model.Term{
                                          variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                                        argument = model.Term{
                                          application = model.Application{
                                            function = model.Term{
                                              variable = model.Name{"hydra.core.lib.strings.isEmpty"}},
                                            argument = model.Term{
                                              variable = model.Name{"s"}}}}}},
                                    argument = model.Term{
                                      pair = (model.Term{variable = model.Name{"subst"}}, model.Term{variable = model.Name{"s"}})⟨model.Term⟩⟨model.Term⟩}}},
                                argument = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      application = model.Application{
                                        function = model.Term{
                                          application = model.Application{
                                            function = model.Term{
                                              variable = model.Name{"go"}},
                                            argument = model.Term{
                                              application = model.Application{
                                                function = model.Term{
                                                  application = model.Application{
                                                    function = model.Term{
                                                      variable = model.Name{"hydra.core.lib.math.add"}},
                                                    argument = model.Term{
                                                      variable = model.Name{"depth"}}}},
                                                argument = model.Term{
                                                  literal = model.Literal{
                                                    integer = model.IntegerValue{
                                                      int32 = 1:int32}}}}}}},
                                        argument = model.Term{
                                          application = model.Application{
                                            function = model.Term{
                                              application = model.Application{
                                                function = model.Term{
                                                  application = model.Application{
                                                    function = model.Term{
                                                      variable = model.Name{"hydra.core.lib.maps.insert"}},
                                                    argument = model.Term{
                                                      literal = model.Literal{
                                                        string = "key"}}}},
                                                argument = model.Term{
                                                  literal = model.Literal{
                                                    string = "val"}}}},
                                            argument = model.Term{
                                              variable = model.Name{"subst"}}}}}},
                                    argument = model.Term{
                                      variable = model.Name{"s"}}}}}}}}}}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"result"},
                    term = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"go"}},
                                argument = model.Term{
                                  literal = model.Literal{
                                    integer = model.IntegerValue{
                                      int32 = 0:int32}}}}},
                            argument = model.Term{
                              variable = model.Name{"hydra.core.lib.maps.empty"}}}},
                        argument = model.Term{variable = model.Name{"input"}}}},
                    typeScheme = none⟨model.TypeScheme⟩},
                  model.Binding{
                    name = model.Name{"subst"},
                    term = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.pairs.first"}},
                        argument = model.Term{
                          variable = model.Name{"result"}}}},
                    typeScheme = none⟨model.TypeScheme⟩},
                  model.Binding{
                    name = model.Name{"body"},
                    term = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.pairs.second"}},
                        argument = model.Term{
                          variable = model.Name{"result"}}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  pair = (model.Term{variable = model.Name{"subst"}}, model.Term{variable = model.Name{"body"}})⟨model.Term⟩⟨model.Term⟩}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            `string`}},
        codomain = model.Type{
          pair = model.PairType{
            first = model.Type{
              map = model.MapType{
                keys = model.Type{
                  literal = model.LiteralType{
                    `string`}},
                values = model.Type{
                  literal = model.LiteralType{
                    `string`}}}},
            second = model.Type{
              literal = model.LiteralType{
                `string`}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```

#### Recursive let with pair return (case on Type)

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
        parameter = model.Name{"typ"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"go"},
                term = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"depth"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"subst"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"t"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  cases = model.CaseStatement{
                                    typeName = model.Name{"hydra.core.model.Type"},
                                    default = given model.Term{
                                        pair = (model.Term{variable = model.Name{"subst"}}, model.Term{variable = model.Name{"t"}})⟨model.Term⟩⟨model.Term⟩},
                                    cases = [
                                      model.CaseAlternative{
                                        name = model.Name{"forall"},
                                        handler = model.Term{
                                          lambda = model.Lambda{
                                            parameter = model.Name{"ft"},
                                            domain = none⟨model.Type⟩,
                                            body = model.Term{
                                              application = model.Application{
                                                function = model.Term{
                                                  application = model.Application{
                                                    function = model.Term{
                                                      application = model.Application{
                                                        function = model.Term{
                                                          variable = model.Name{"go"}},
                                                        argument = model.Term{
                                                          application = model.Application{
                                                            function = model.Term{
                                                              application = model.Application{
                                                                function = model.Term{
                                                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                                                argument = model.Term{
                                                                  variable = model.Name{"depth"}}}},
                                                            argument = model.Term{
                                                              literal = model.Literal{
                                                                integer = model.IntegerValue{
                                                                  int32 = 1:int32}}}}}}},
                                                    argument = model.Term{
                                                      application = model.Application{
                                                        function = model.Term{
                                                          application = model.Application{
                                                            function = model.Term{
                                                              application = model.Application{
                                                                function = model.Term{
                                                                  variable = model.Name{"hydra.core.lib.maps.insert"}},
                                                                argument = model.Term{
                                                                  application = model.Application{
                                                                    function = model.Term{
                                                                      project = model.Projection{
                                                                        typeName = model.Name{"hydra.core.model.ForallType"},
                                                                        fieldName = model.Name{"parameter"}}},
                                                                    argument = model.Term{
                                                                      variable = model.Name{"ft"}}}}}},
                                                            argument = model.Term{
                                                              wrap = model.WrappedTerm{
                                                                typeName = model.Name{"hydra.core.model.Name"},
                                                                body = model.Term{
                                                                  application = model.Application{
                                                                    function = model.Term{
                                                                      application = model.Application{
                                                                        function = model.Term{
                                                                          variable = model.Name{"hydra.core.lib.strings.concat2"}},
                                                                        argument = model.Term{
                                                                          literal = model.Literal{
                                                                            string = "_"}}}},
                                                                    argument = model.Term{
                                                                      application = model.Application{
                                                                        function = model.Term{
                                                                          variable = model.Name{"hydra.core.lib.literals.printInt32"}},
                                                                        argument = model.Term{
                                                                          variable = model.Name{"depth"}}}}}}}}}},
                                                        argument = model.Term{
                                                          variable = model.Name{"subst"}}}}}},
                                                argument = model.Term{
                                                  application = model.Application{
                                                    function = model.Term{
                                                      project = model.Projection{
                                                        typeName = model.Name{"hydra.core.model.ForallType"},
                                                        fieldName = model.Name{"body"}}},
                                                    argument = model.Term{
                                                      variable = model.Name{"ft"}}}}}}}}}]}},
                                argument = model.Term{
                                  variable = model.Name{"t"}}}}}}}}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"result"},
                    term = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"go"}},
                                argument = model.Term{
                                  literal = model.Literal{
                                    integer = model.IntegerValue{
                                      int32 = 0:int32}}}}},
                            argument = model.Term{
                              variable = model.Name{"hydra.core.lib.maps.empty"}}}},
                        argument = model.Term{variable = model.Name{"typ"}}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  pair = (
                      model.Term{
                        application = model.Application{
                          function = model.Term{variable = model.Name{"hydra.core.lib.pairs.first"}},
                          argument = model.Term{variable = model.Name{"result"}}}},
                      model.Term{
                        application = model.Application{
                          function = model.Term{variable = model.Name{"hydra.core.lib.pairs.second"}},
                          argument = model.Term{variable = model.Name{"result"}}}})⟨model.Term⟩⟨model.Term⟩}}}}}}})
expected: print.model.typeScheme
  model.TypeScheme{
    variables = []⟨model.Name⟩,
    body = model.Type{
      function = model.FunctionType{
        domain = model.Type{
          variable = model.Name{"hydra.core.model.Type"}},
        codomain = model.Type{
          pair = model.PairType{
            first = model.Type{
              map = model.MapType{
                keys = model.Type{
                  variable = model.Name{"hydra.core.model.Name"}},
                values = model.Type{
                  variable = model.Name{"hydra.core.model.Name"}}}},
            second = model.Type{
              variable = model.Name{"hydra.core.model.Type"}}}}}},
    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}
```
