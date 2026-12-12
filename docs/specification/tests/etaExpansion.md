<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.etaExpansion

Generated from the kernel test module `hydra.core.test.etaExpansion` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/etaExpansion.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.reduction as reduction
import hydra.core.test.testGraph as testGraph
import hydra.core.test.testTypes as testTypes
import hydra.core.testing as testing
```

## eta expansion

### Partial application of primitives

#### Bare primitives are not expanded

##### unary primitive

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}})
expected: print.model.term model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}}
```

##### binary primitive

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{variable = model.Name{"hydra.core.lib.strings.splitOn"}})
expected: print.model.term model.Term{variable = model.Name{"hydra.core.lib.strings.splitOn"}}
```

#### Partially applied primitives expand with lambdas

##### binary primitive with one argument

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.strings.splitOn"}},
        argument = model.Term{literal = model.Literal{string = "foo"}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"v1"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.strings.splitOn"}},
              argument = model.Term{
                literal = model.Literal{
                  string = "foo"}}}},
          argument = model.Term{
            variable = model.Name{"v1"}}}}}}
```

##### ternary primitive with one argument

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.foldl"}},
        argument = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"v1"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"v2"},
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
                        variable = model.Name{"f"}}}},
                  argument = model.Term{
                    variable = model.Name{"v1"}}}},
              argument = model.Term{
                variable = model.Name{"v2"}}}}}}}}
```

#### Fully applied primitives are not expanded

##### unary primitive

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.strings.toLower"}},
        argument = model.Term{literal = model.Literal{string = "FOO"}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        variable = model.Name{"hydra.core.lib.strings.toLower"}},
      argument = model.Term{literal = model.Literal{string = "FOO"}}}}
```

##### binary primitive

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.splitOn"}},
            argument = model.Term{
              literal = model.Literal{
                string = ","}}}},
        argument = model.Term{literal = model.Literal{string = "a,b,c"}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.strings.splitOn"}},
          argument = model.Term{
            literal = model.Literal{
              string = ","}}}},
      argument = model.Term{literal = model.Literal{string = "a,b,c"}}}}
```

#### Record projections

##### Bare projections expand with a lambda

###### projection without argument

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{project = model.Projection{typeName = testTypes.testTypePersonName, fieldName = model.Name{"firstName"}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"v1"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        application = model.Application{
          function = model.Term{
            project = model.Projection{
              typeName = testTypes.testTypePersonName,
              fieldName = model.Name{"firstName"}}},
          argument = model.Term{
            variable = model.Name{"v1"}}}}}}
```

##### Applied projections are not expanded

###### projection with argument

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          project = model.Projection{
            typeName = testTypes.testTypePersonName,
            fieldName = model.Name{"firstName"}}},
        argument = model.Term{variable = model.Name{"person"}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        project = model.Projection{
          typeName = testTypes.testTypePersonName,
          fieldName = model.Name{"firstName"}}},
      argument = model.Term{variable = model.Name{"person"}}}}
```

###### projection applied to a record

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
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
            typeName = testTypes.testTypePersonName,
            fields = [
              model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "John"}}},
              model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Doe"}}}]}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        project = model.Projection{
          typeName = testTypes.testTypePersonName,
          fieldName = model.Name{"firstName"}}},
      argument = model.Term{
        record = model.Record{
          typeName = testTypes.testTypePersonName,
          fields = [
            model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "John"}}},
            model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Doe"}}}]}}}}
```

##### Projections nested in other structures

###### projection in a list

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [
        model.Term{project = model.Projection{typeName = testTypes.testTypePersonName, fieldName = model.Name{"firstName"}}},
        model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}}]})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"v1"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            application = model.Application{
              function = model.Term{
                project = model.Projection{
                  typeName = testTypes.testTypePersonName,
                  fieldName = model.Name{"firstName"}}},
              argument = model.Term{
                variable = model.Name{"v1"}}}}}},
      model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}}]}
```

###### projection in a tuple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      pair = (
          model.Term{project = model.Projection{typeName = testTypes.testTypePersonName, fieldName = model.Name{"firstName"}}},
          model.Term{literal = model.Literal{string = "default"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.term
  model.Term{
    pair = (
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"v1"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  project = model.Projection{
                    typeName = testTypes.testTypePersonName,
                    fieldName = model.Name{"firstName"}}},
                argument = model.Term{
                  variable = model.Name{"v1"}}}}}},
        model.Term{literal = model.Literal{string = "default"}})⟨model.Term⟩⟨model.Term⟩}
```

###### projection in let binding

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"getter"},
            term = model.Term{
              project = model.Projection{
                typeName = testTypes.testTypePersonName,
                fieldName = model.Name{"firstName"}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"getter"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"getter"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"v1"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    project = model.Projection{
                      typeName = testTypes.testTypePersonName,
                      fieldName = model.Name{"firstName"}}},
                  argument = model.Term{
                    variable = model.Name{"v1"}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"getter"}}}}
```

###### projection in lambda body

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          project = model.Projection{
            typeName = testTypes.testTypePersonName,
            fieldName = model.Name{"firstName"}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"v1"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            application = model.Application{
              function = model.Term{
                project = model.Projection{
                  typeName = testTypes.testTypePersonName,
                  fieldName = model.Name{"firstName"}}},
              argument = model.Term{
                variable = model.Name{"v1"}}}}}}}}
```

##### Function-valued projections

###### projection of function-valued field applied to arguments should not be expanded

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              typeApplication = model.TypeApplicationTerm{
                body = model.Term{
                  typeApplication = model.TypeApplicationTerm{
                    body = model.Term{
                      typeApplication = model.TypeApplicationTerm{
                        body = model.Term{
                          project = model.Projection{
                            typeName = testTypes.testTypeTripleName,
                            fieldName = model.Name{"first"}}},
                        type = model.Type{
                          function = model.FunctionType{
                            domain = model.Type{
                              literal = model.LiteralType{
                                `string`}},
                            codomain = model.Type{
                              literal = model.LiteralType{
                                `string`}}}}}},
                    type = model.Type{
                      literal = model.LiteralType{
                        `string`}}}},
                type = model.Type{
                  literal = model.LiteralType{
                    `string`}}}},
            argument = model.Term{
              typeApplication = model.TypeApplicationTerm{
                body = model.Term{
                  typeApplication = model.TypeApplicationTerm{
                    body = model.Term{
                      typeApplication = model.TypeApplicationTerm{
                        body = model.Term{
                          record = model.Record{
                            typeName = testTypes.testTypeTripleName,
                            fields = [
                              model.Field{name = model.Name{"first"}, term = model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}}},
                              model.Field{name = model.Name{"second"}, term = model.Term{literal = model.Literal{string = "middle"}}},
                              model.Field{name = model.Name{"third"}, term = model.Term{literal = model.Literal{string = "last"}}}]}},
                        type = model.Type{
                          function = model.FunctionType{
                            domain = model.Type{
                              literal = model.LiteralType{
                                `string`}},
                            codomain = model.Type{
                              literal = model.LiteralType{
                                `string`}}}}}},
                    type = model.Type{
                      literal = model.LiteralType{
                        `string`}}}},
                type = model.Type{
                  literal = model.LiteralType{
                    `string`}}}}}},
        argument = model.Term{literal = model.Literal{string = "DATA"}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            typeApplication = model.TypeApplicationTerm{
              body = model.Term{
                typeApplication = model.TypeApplicationTerm{
                  body = model.Term{
                    typeApplication = model.TypeApplicationTerm{
                      body = model.Term{
                        project = model.Projection{
                          typeName = testTypes.testTypeTripleName,
                          fieldName = model.Name{"first"}}},
                      type = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            literal = model.LiteralType{
                              `string`}},
                          codomain = model.Type{
                            literal = model.LiteralType{
                              `string`}}}}}},
                  type = model.Type{
                    literal = model.LiteralType{
                      `string`}}}},
              type = model.Type{
                literal = model.LiteralType{
                  `string`}}}},
          argument = model.Term{
            typeApplication = model.TypeApplicationTerm{
              body = model.Term{
                typeApplication = model.TypeApplicationTerm{
                  body = model.Term{
                    typeApplication = model.TypeApplicationTerm{
                      body = model.Term{
                        record = model.Record{
                          typeName = testTypes.testTypeTripleName,
                          fields = [
                            model.Field{name = model.Name{"first"}, term = model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}}},
                            model.Field{name = model.Name{"second"}, term = model.Term{literal = model.Literal{string = "middle"}}},
                            model.Field{name = model.Name{"third"}, term = model.Term{literal = model.Literal{string = "last"}}}]}},
                      type = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            literal = model.LiteralType{
                              `string`}},
                          codomain = model.Type{
                            literal = model.LiteralType{
                              `string`}}}}}},
                  type = model.Type{
                    literal = model.LiteralType{
                      `string`}}}},
              type = model.Type{
                literal = model.LiteralType{
                  `string`}}}}}},
      argument = model.Term{literal = model.Literal{string = "DATA"}}}}
```

### Polymorphic terms (System F)

#### Type lambdas in let bindings

##### polymorphic identity function

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"id"},
            term = model.Term{
              typeLambda = model.TypeLambda{
                parameter = model.Name{"a"},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = given model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"a"}},
                    codomain = model.Type{
                      variable = model.Name{"a"}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{variable = model.Name{"id"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"id"},
          term = model.Term{
            typeLambda = model.TypeLambda{
              parameter = model.Name{"a"},
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}},
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"a"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"a"}},
                  codomain = model.Type{
                    variable = model.Name{"a"}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{variable = model.Name{"id"}}}}
```

##### monomorphic partially applied primitive

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"partial"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.strings.splitOn"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "foo"}}}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    codomain = model.Type{
                      list = model.Type{
                        literal = model.LiteralType{
                          `string`}}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{variable = model.Name{"partial"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"partial"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"v1"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"hydra.core.lib.strings.splitOn"}},
                      argument = model.Term{
                        literal = model.Literal{
                          string = "foo"}}}},
                  argument = model.Term{
                    variable = model.Name{"v1"}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      `string`}},
                  codomain = model.Type{
                    list = model.Type{
                      literal = model.LiteralType{
                        `string`}}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{variable = model.Name{"partial"}}}}
```

##### monomorphic projection

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"getter"},
            term = model.Term{
              project = model.Projection{
                typeName = testTypes.testTypePersonName,
                fieldName = model.Name{"firstName"}}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"Person"}},
                    codomain = model.Type{
                      literal = model.LiteralType{
                        `string`}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{variable = model.Name{"getter"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"getter"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"v1"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    project = model.Projection{
                      typeName = testTypes.testTypePersonName,
                      fieldName = model.Name{"firstName"}}},
                  argument = model.Term{
                    variable = model.Name{"v1"}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"Person"}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      `string`}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{variable = model.Name{"getter"}}}}
```

#### Type applications of polymorphic bindings

##### polymorphic variable with type application

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"id"},
            term = model.Term{
              typeLambda = model.TypeLambda{
                parameter = model.Name{"a"},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = given model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"a"}},
                    codomain = model.Type{
                      variable = model.Name{"a"}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          typeApplication = model.TypeApplicationTerm{
            body = model.Term{
              variable = model.Name{"id"}},
            type = model.Type{
              literal = model.LiteralType{
                `string`}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"id"},
          term = model.Term{
            typeLambda = model.TypeLambda{
              parameter = model.Name{"a"},
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}},
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"a"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"a"}},
                  codomain = model.Type{
                    variable = model.Name{"a"}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        typeApplication = model.TypeApplicationTerm{
          body = model.Term{
            variable = model.Name{"id"}},
          type = model.Type{
            literal = model.LiteralType{
              `string`}}}}}}
```

##### type application of identity applied to binary function with no arguments

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"id"},
            term = model.Term{
              typeLambda = model.TypeLambda{
                parameter = model.Name{"a"},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = given model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"a"}},
                    codomain = model.Type{
                      variable = model.Name{"a"}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              typeApplication = model.TypeApplicationTerm{
                body = model.Term{
                  variable = model.Name{"id"}},
                type = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    codomain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          literal = model.LiteralType{
                            `string`}},
                        codomain = model.Type{
                          list = model.Type{
                            literal = model.LiteralType{
                              `string`}}}}}}}}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lib.strings.splitOn"}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"id"},
          term = model.Term{
            typeLambda = model.TypeLambda{
              parameter = model.Name{"a"},
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}},
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"a"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"a"}},
                  codomain = model.Type{
                    variable = model.Name{"a"}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            typeApplication = model.TypeApplicationTerm{
              body = model.Term{
                variable = model.Name{"id"}},
              type = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      `string`}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          `string`}},
                      codomain = model.Type{
                        list = model.Type{
                          literal = model.LiteralType{
                            `string`}}}}}}}}},
          argument = model.Term{
            variable = model.Name{"hydra.core.lib.strings.splitOn"}}}}}}
```

##### type application of identity applied to partially applied binary function

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"id"},
            term = model.Term{
              typeLambda = model.TypeLambda{
                parameter = model.Name{"a"},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = given model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"a"}},
                    codomain = model.Type{
                      variable = model.Name{"a"}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              typeApplication = model.TypeApplicationTerm{
                body = model.Term{
                  variable = model.Name{"id"}},
                type = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    codomain = model.Type{
                      list = model.Type{
                        literal = model.LiteralType{
                          `string`}}}}}}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.strings.splitOn"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = ","}}}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"id"},
          term = model.Term{
            typeLambda = model.TypeLambda{
              parameter = model.Name{"a"},
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}},
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"a"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"a"}},
                  codomain = model.Type{
                    variable = model.Name{"a"}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            typeApplication = model.TypeApplicationTerm{
              body = model.Term{
                variable = model.Name{"id"}},
              type = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      `string`}},
                  codomain = model.Type{
                    list = model.Type{
                      literal = model.LiteralType{
                        `string`}}}}}}},
          argument = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"v1"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"hydra.core.lib.strings.splitOn"}},
                      argument = model.Term{
                        literal = model.Literal{
                          string = ","}}}},
                  argument = model.Term{
                    variable = model.Name{"v1"}}}}}}}}}}
```

##### type application of identity applied to fully applied binary function

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"id"},
            term = model.Term{
              typeLambda = model.TypeLambda{
                parameter = model.Name{"a"},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = given model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"a"}},
                    codomain = model.Type{
                      variable = model.Name{"a"}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              typeApplication = model.TypeApplicationTerm{
                body = model.Term{
                  variable = model.Name{"id"}},
                type = model.Type{
                  list = model.Type{
                    literal = model.LiteralType{
                      `string`}}}}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.strings.splitOn"}},
                    argument = model.Term{
                      literal = model.Literal{
                        string = ","}}}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "foo,bar"}}}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"id"},
          term = model.Term{
            typeLambda = model.TypeLambda{
              parameter = model.Name{"a"},
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}},
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"a"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"a"}},
                  codomain = model.Type{
                    variable = model.Name{"a"}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            typeApplication = model.TypeApplicationTerm{
              body = model.Term{
                variable = model.Name{"id"}},
              type = model.Type{
                list = model.Type{
                  literal = model.LiteralType{
                    `string`}}}}},
          argument = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.strings.splitOn"}},
                  argument = model.Term{
                    literal = model.Literal{
                      string = ","}}}},
              argument = model.Term{
                literal = model.Literal{
                  string = "foo,bar"}}}}}}}}
```

##### type application of identity applied to binary function, then applied to one argument

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"id"},
            term = model.Term{
              typeLambda = model.TypeLambda{
                parameter = model.Name{"a"},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = given model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"a"}},
                    codomain = model.Type{
                      variable = model.Name{"a"}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  typeApplication = model.TypeApplicationTerm{
                    body = model.Term{
                      variable = model.Name{"id"}},
                    type = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          literal = model.LiteralType{
                            `string`}},
                        codomain = model.Type{
                          function = model.FunctionType{
                            domain = model.Type{
                              literal = model.LiteralType{
                                `string`}},
                            codomain = model.Type{
                              list = model.Type{
                                literal = model.LiteralType{
                                  `string`}}}}}}}}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lib.strings.splitOn"}}}},
            argument = model.Term{
              literal = model.Literal{
                string = ","}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"id"},
          term = model.Term{
            typeLambda = model.TypeLambda{
              parameter = model.Name{"a"},
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}},
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"a"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"a"}},
                  codomain = model.Type{
                    variable = model.Name{"a"}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"v1"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    application = model.Application{
                      function = model.Term{
                        typeApplication = model.TypeApplicationTerm{
                          body = model.Term{
                            variable = model.Name{"id"}},
                          type = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                literal = model.LiteralType{
                                  `string`}},
                              codomain = model.Type{
                                function = model.FunctionType{
                                  domain = model.Type{
                                    literal = model.LiteralType{
                                      `string`}},
                                  codomain = model.Type{
                                    list = model.Type{
                                      literal = model.LiteralType{
                                        `string`}}}}}}}}},
                      argument = model.Term{
                        variable = model.Name{"hydra.core.lib.strings.splitOn"}}}},
                  argument = model.Term{
                    literal = model.Literal{
                      string = ","}}}},
              argument = model.Term{
                variable = model.Name{"v1"}}}}}}}}
```

##### type application of identity applied to binary function, then fully applied to two arguments

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"id"},
            term = model.Term{
              typeLambda = model.TypeLambda{
                parameter = model.Name{"a"},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = given model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"a"}},
                    codomain = model.Type{
                      variable = model.Name{"a"}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      typeApplication = model.TypeApplicationTerm{
                        body = model.Term{
                          variable = model.Name{"id"}},
                        type = model.Type{
                          function = model.FunctionType{
                            domain = model.Type{
                              literal = model.LiteralType{
                                `string`}},
                            codomain = model.Type{
                              function = model.FunctionType{
                                domain = model.Type{
                                  literal = model.LiteralType{
                                    `string`}},
                                codomain = model.Type{
                                  list = model.Type{
                                    literal = model.LiteralType{
                                      `string`}}}}}}}}},
                    argument = model.Term{
                      variable = model.Name{"hydra.core.lib.strings.splitOn"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    string = ","}}}},
            argument = model.Term{
              literal = model.Literal{
                string = "foo,bar"}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"id"},
          term = model.Term{
            typeLambda = model.TypeLambda{
              parameter = model.Name{"a"},
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}},
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"a"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"a"}},
                  codomain = model.Type{
                    variable = model.Name{"a"}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    typeApplication = model.TypeApplicationTerm{
                      body = model.Term{
                        variable = model.Name{"id"}},
                      type = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            literal = model.LiteralType{
                              `string`}},
                          codomain = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                literal = model.LiteralType{
                                  `string`}},
                              codomain = model.Type{
                                list = model.Type{
                                  literal = model.LiteralType{
                                    `string`}}}}}}}}},
                  argument = model.Term{
                    variable = model.Name{"hydra.core.lib.strings.splitOn"}}}},
              argument = model.Term{
                literal = model.Literal{
                  string = ","}}}},
          argument = model.Term{
            literal = model.Literal{
              string = "foo,bar"}}}}}}
```

### Higher-Order Functions

#### Functions that return functions

##### lambda returning bare binary primitive

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{variable = model.Name{"hydra.core.lib.strings.splitOn"}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{variable = model.Name{"hydra.core.lib.strings.splitOn"}}}}
```

##### lambda returning bare unary primitive

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}}}}
```

##### lambda returning partially applied primitive

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.splitOn"}},
            argument = model.Term{
              literal = model.Literal{
                string = ","}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"v1"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.strings.splitOn"}},
                  argument = model.Term{
                    literal = model.Literal{
                      string = ","}}}},
              argument = model.Term{
                variable = model.Name{"v1"}}}}}}}}
```

##### lambda returning fully applied primitive

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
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
                  variable = model.Name{"hydra.core.lib.strings.splitOn"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = ","}}}},
            argument = model.Term{
              variable = model.Name{"x"}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.strings.splitOn"}},
              argument = model.Term{
                literal = model.Literal{
                  string = ","}}}},
          argument = model.Term{
            variable = model.Name{"x"}}}}}}
```

##### lambda returning bare projection

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"person"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          project = model.Projection{
            typeName = testTypes.testTypePersonName,
            fieldName = model.Name{"firstName"}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"person"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"v1"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            application = model.Application{
              function = model.Term{
                project = model.Projection{
                  typeName = testTypes.testTypePersonName,
                  fieldName = model.Name{"firstName"}}},
              argument = model.Term{
                variable = model.Name{"v1"}}}}}}}}
```

##### nested lambdas with partial application in body

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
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
                  variable = model.Name{"hydra.core.lib.strings.splitOn"}},
                argument = model.Term{
                  variable = model.Name{"x"}}}}}}}})
expected: print.model.term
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
              parameter = model.Name{"v1"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"hydra.core.lib.strings.splitOn"}},
                      argument = model.Term{
                        variable = model.Name{"x"}}}},
                  argument = model.Term{
                    variable = model.Name{"v1"}}}}}}}}}}
```

##### lambda returning lambda returning partial application

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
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
                      variable = model.Name{"hydra.core.lib.strings.splitOn"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}}}}}})
expected: print.model.term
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
                lambda = model.Lambda{
                  parameter = model.Name{"v1"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"hydra.core.lib.strings.splitOn"}},
                          argument = model.Term{
                            variable = model.Name{"x"}}}},
                      argument = model.Term{
                        variable = model.Name{"v1"}}}}}}}}}}}}
```

### Let terms

#### partial application of a let-bound function

##### simple

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"helper"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"arg1"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"arg2"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"arg3"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.strings.concat"}},
                            argument = model.Term{
                              list = [
                                model.Term{variable = model.Name{"arg1"}},
                                model.Term{variable = model.Name{"arg2"}},
                                model.Term{variable = model.Name{"arg3"}}]}}}}}}}}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    codomain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          literal = model.LiteralType{
                            `string`}},
                        codomain = model.Type{
                          function = model.FunctionType{
                            domain = model.Type{
                              literal = model.LiteralType{
                                `string`}},
                            codomain = model.Type{
                              literal = model.LiteralType{
                                `string`}}}}}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"helper"}},
            argument = model.Term{
              literal = model.Literal{
                string = "foo"}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"helper"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"arg1"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"arg2"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"arg3"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"hydra.core.lib.strings.concat"}},
                          argument = model.Term{
                            list = [
                              model.Term{variable = model.Name{"arg1"}},
                              model.Term{variable = model.Name{"arg2"}},
                              model.Term{variable = model.Name{"arg3"}}]}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      `string`}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          `string`}},
                      codomain = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            literal = model.LiteralType{
                              `string`}},
                          codomain = model.Type{
                            literal = model.LiteralType{
                              `string`}}}}}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"v1"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"v2"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    application = model.Application{
                      function = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"helper"}},
                          argument = model.Term{
                            literal = model.Literal{
                              string = "foo"}}}},
                      argument = model.Term{
                        variable = model.Name{"v1"}}}},
                  argument = model.Term{
                    variable = model.Name{"v2"}}}}}}}}}}
```

##### in a fold

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"helper"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"arg1"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"arg2"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"arg3"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"hydra.core.lib.strings.concat"}},
                            argument = model.Term{
                              list = [
                                model.Term{variable = model.Name{"arg1"}},
                                model.Term{variable = model.Name{"arg2"}},
                                model.Term{variable = model.Name{"arg3"}}]}}}}}}}}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    codomain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          literal = model.LiteralType{
                            `string`}},
                        codomain = model.Type{
                          function = model.FunctionType{
                            domain = model.Type{
                              literal = model.LiteralType{
                                `string`}},
                            codomain = model.Type{
                              literal = model.LiteralType{
                                `string`}}}}}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      typeApplication = model.TypeApplicationTerm{
                        body = model.Term{
                          typeApplication = model.TypeApplicationTerm{
                            body = model.Term{
                              variable = model.Name{"hydra.core.lib.lists.foldl"}},
                            type = model.Type{
                              literal = model.LiteralType{
                                `string`}}}},
                        type = model.Type{
                          literal = model.LiteralType{
                            `string`}}}},
                    argument = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"helper"}},
                        argument = model.Term{
                          literal = model.Literal{
                            string = "foo"}}}}}},
                argument = model.Term{
                  literal = model.Literal{
                    string = ""}}}},
            argument = model.Term{
              list = [model.Term{literal = model.Literal{string = "bar"}}, model.Term{literal = model.Literal{string = "baz"}}]}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"helper"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"arg1"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"arg2"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"arg3"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"hydra.core.lib.strings.concat"}},
                          argument = model.Term{
                            list = [
                              model.Term{variable = model.Name{"arg1"}},
                              model.Term{variable = model.Name{"arg2"}},
                              model.Term{variable = model.Name{"arg3"}}]}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      `string`}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          `string`}},
                      codomain = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            literal = model.LiteralType{
                              `string`}},
                          codomain = model.Type{
                            literal = model.LiteralType{
                              `string`}}}}}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    typeApplication = model.TypeApplicationTerm{
                      body = model.Term{
                        typeApplication = model.TypeApplicationTerm{
                          body = model.Term{
                            variable = model.Name{"hydra.core.lib.lists.foldl"}},
                          type = model.Type{
                            literal = model.LiteralType{
                              `string`}}}},
                      type = model.Type{
                        literal = model.LiteralType{
                          `string`}}}},
                  argument = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"v1"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"v2"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            application = model.Application{
                              function = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    application = model.Application{
                                      function = model.Term{
                                        variable = model.Name{"helper"}},
                                      argument = model.Term{
                                        literal = model.Literal{
                                          string = "foo"}}}},
                                  argument = model.Term{
                                    variable = model.Name{"v1"}}}},
                              argument = model.Term{
                                variable = model.Name{"v2"}}}}}}}}}},
              argument = model.Term{
                literal = model.Literal{
                  string = ""}}}},
          argument = model.Term{
            list = [model.Term{literal = model.Literal{string = "bar"}}, model.Term{literal = model.Literal{string = "baz"}}]}}}}}
```

##### within another let binding

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"tryme"},
            term = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"helper"},
                    term = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"arg1"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"arg2"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"arg3"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.strings.concat"}},
                                    argument = model.Term{
                                      list = [
                                        model.Term{variable = model.Name{"arg1"}},
                                        model.Term{variable = model.Name{"arg2"}},
                                        model.Term{variable = model.Name{"arg3"}}]}}}}}}}}},
                    typeScheme = given model.TypeScheme{
                        variables = []⟨model.Name⟩,
                        body = model.Type{
                          function = model.FunctionType{
                            domain = model.Type{
                              literal = model.LiteralType{
                                `string`}},
                            codomain = model.Type{
                              function = model.FunctionType{
                                domain = model.Type{
                                  literal = model.LiteralType{
                                    `string`}},
                                codomain = model.Type{
                                  function = model.FunctionType{
                                    domain = model.Type{
                                      literal = model.LiteralType{
                                        `string`}},
                                    codomain = model.Type{
                                      literal = model.LiteralType{
                                        `string`}}}}}}}},
                        constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"helper"}},
                    argument = model.Term{
                      literal = model.Literal{
                        string = "foo"}}}}}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    codomain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          literal = model.LiteralType{
                            `string`}},
                        codomain = model.Type{
                          literal = model.LiteralType{
                            `string`}}}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{`unit`}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"tryme"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"helper"},
                  term = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"arg1"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"arg2"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"arg3"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    variable = model.Name{"hydra.core.lib.strings.concat"}},
                                  argument = model.Term{
                                    list = [
                                      model.Term{variable = model.Name{"arg1"}},
                                      model.Term{variable = model.Name{"arg2"}},
                                      model.Term{variable = model.Name{"arg3"}}]}}}}}}}}},
                  typeScheme = given model.TypeScheme{
                      variables = []⟨model.Name⟩,
                      body = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            literal = model.LiteralType{
                              `string`}},
                          codomain = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                literal = model.LiteralType{
                                  `string`}},
                              codomain = model.Type{
                                function = model.FunctionType{
                                  domain = model.Type{
                                    literal = model.LiteralType{
                                      `string`}},
                                  codomain = model.Type{
                                    literal = model.LiteralType{
                                      `string`}}}}}}}},
                      constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"v1"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"v2"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            application = model.Application{
                              function = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    variable = model.Name{"helper"}},
                                  argument = model.Term{
                                    literal = model.Literal{
                                      string = "foo"}}}},
                              argument = model.Term{
                                variable = model.Name{"v1"}}}},
                          argument = model.Term{
                            variable = model.Name{"v2"}}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      `string`}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          `string`}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          `string`}}}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{`unit`}}}
```

### Case statements

#### monomorphic at top level

##### non-applied case statement

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      cases = model.CaseStatement{
        typeName = testTypes.testTypeUnionMonomorphicName,
        default = given model.Term{literal = model.Literal{string = "other"}},
        cases = [
          model.CaseAlternative{
            name = model.Name{"string"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"s"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"s"}}}}}]}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"v1"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        application = model.Application{
          function = model.Term{
            cases = model.CaseStatement{
              typeName = testTypes.testTypeUnionMonomorphicName,
              default = given model.Term{
                  literal = model.Literal{
                    string = "other"}},
              cases = [
                model.CaseAlternative{
                  name = model.Name{"string"},
                  handler = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"s"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{variable = model.Name{"s"}}}}}]}},
          argument = model.Term{
            variable = model.Name{"v1"}}}}}}
```

##### applied case statement

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          cases = model.CaseStatement{
            typeName = testTypes.testTypeUnionMonomorphicName,
            default = given model.Term{
                literal = model.Literal{
                  string = "other"}},
            cases = [
              model.CaseAlternative{
                name = model.Name{"string"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"s"},
                    domain = given model.Type{
                        literal = model.LiteralType{
                          `string`}},
                    body = model.Term{variable = model.Name{"s"}}}}}]}},
        argument = model.Term{
          inject = model.Injection{
            typeName = testTypes.testTypeUnionMonomorphicName,
            field = model.Field{
              name = model.Name{"string"},
              term = model.Term{
                literal = model.Literal{
                  string = "foo"}}}}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        cases = model.CaseStatement{
          typeName = testTypes.testTypeUnionMonomorphicName,
          default = given model.Term{
              literal = model.Literal{
                string = "other"}},
          cases = [
            model.CaseAlternative{
              name = model.Name{"string"},
              handler = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"s"},
                  domain = given model.Type{
                      literal = model.LiteralType{
                        `string`}},
                  body = model.Term{variable = model.Name{"s"}}}}}]}},
      argument = model.Term{
        inject = model.Injection{
          typeName = testTypes.testTypeUnionMonomorphicName,
          field = model.Field{
            name = model.Name{"string"},
            term = model.Term{
              literal = model.Literal{
                string = "foo"}}}}}}}
```

##### applied case statement in lambda

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = given model.Type{variable = testTypes.testTypeUnionMonomorphicName},
        body = model.Term{
          application = model.Application{
            function = model.Term{
              cases = model.CaseStatement{
                typeName = testTypes.testTypeUnionMonomorphicName,
                default = given model.Term{
                    literal = model.Literal{
                      string = "other"}},
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"string"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"s"},
                        domain = given model.Type{
                            literal = model.LiteralType{
                              `string`}},
                        body = model.Term{variable = model.Name{"s"}}}}}]}},
            argument = model.Term{
              variable = model.Name{"x"}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = given model.Type{variable = testTypes.testTypeUnionMonomorphicName},
      body = model.Term{
        application = model.Application{
          function = model.Term{
            cases = model.CaseStatement{
              typeName = testTypes.testTypeUnionMonomorphicName,
              default = given model.Term{
                  literal = model.Literal{
                    string = "other"}},
              cases = [
                model.CaseAlternative{
                  name = model.Name{"string"},
                  handler = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"s"},
                      domain = given model.Type{
                          literal = model.LiteralType{
                            `string`}},
                      body = model.Term{variable = model.Name{"s"}}}}}]}},
          argument = model.Term{
            variable = model.Name{"x"}}}}}}
```

#### monomorphic in let binding

##### non-applied case statement

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"test"},
            term = model.Term{
              cases = model.CaseStatement{
                typeName = testTypes.testTypeUnionMonomorphicName,
                default = given model.Term{
                    literal = model.Literal{
                      string = "other"}},
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"string"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"s"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{variable = model.Name{"s"}}}}}]}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = testTypes.testTypeUnionMonomorphicName},
                    codomain = model.Type{
                      literal = model.LiteralType{
                        `string`}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{literal = model.Literal{string = "ignored"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"test"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"v1"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    cases = model.CaseStatement{
                      typeName = testTypes.testTypeUnionMonomorphicName,
                      default = given model.Term{
                          literal = model.Literal{
                            string = "other"}},
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"string"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"s"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"s"}}}}}]}},
                  argument = model.Term{
                    variable = model.Name{"v1"}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = testTypes.testTypeUnionMonomorphicName},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      `string`}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{literal = model.Literal{string = "ignored"}}}}
```

##### applied case statement

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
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
                    typeName = testTypes.testTypeUnionMonomorphicName,
                    default = given model.Term{
                        literal = model.Literal{
                          string = "other"}},
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"string"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"s"},
                            domain = given model.Type{
                                literal = model.LiteralType{
                                  `string`}},
                            body = model.Term{variable = model.Name{"s"}}}}}]}},
                argument = model.Term{
                  inject = model.Injection{
                    typeName = testTypes.testTypeUnionMonomorphicName,
                    field = model.Field{
                      name = model.Name{"string"},
                      term = model.Term{
                        literal = model.Literal{
                          string = "foo"}}}}}}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{literal = model.LiteralType{`string`}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{literal = model.Literal{string = "ignored"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"test"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                cases = model.CaseStatement{
                  typeName = testTypes.testTypeUnionMonomorphicName,
                  default = given model.Term{
                      literal = model.Literal{
                        string = "other"}},
                  cases = [
                    model.CaseAlternative{
                      name = model.Name{"string"},
                      handler = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"s"},
                          domain = given model.Type{
                              literal = model.LiteralType{
                                `string`}},
                          body = model.Term{variable = model.Name{"s"}}}}}]}},
              argument = model.Term{
                inject = model.Injection{
                  typeName = testTypes.testTypeUnionMonomorphicName,
                  field = model.Field{
                    name = model.Name{"string"},
                    term = model.Term{
                      literal = model.Literal{
                        string = "foo"}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{literal = model.LiteralType{`string`}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{literal = model.Literal{string = "ignored"}}}}
```

##### applied case statement in lambda

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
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
                domain = given model.Type{
                    variable = testTypes.testTypeUnionMonomorphicName},
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      cases = model.CaseStatement{
                        typeName = testTypes.testTypeUnionMonomorphicName,
                        default = given model.Term{
                            literal = model.Literal{
                              string = "other"}},
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"string"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"s"},
                                domain = given model.Type{
                                    literal = model.LiteralType{
                                      `string`}},
                                body = model.Term{variable = model.Name{"s"}}}}}]}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    codomain = model.Type{
                      literal = model.LiteralType{
                        `string`}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{literal = model.Literal{string = "ignored"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"test"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x"},
              domain = given model.Type{
                  variable = testTypes.testTypeUnionMonomorphicName},
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    cases = model.CaseStatement{
                      typeName = testTypes.testTypeUnionMonomorphicName,
                      default = given model.Term{
                          literal = model.Literal{
                            string = "other"}},
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"string"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"s"},
                              domain = given model.Type{
                                  literal = model.LiteralType{
                                    `string`}},
                              body = model.Term{variable = model.Name{"s"}}}}}]}},
                  argument = model.Term{
                    variable = model.Name{"x"}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      `string`}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      `string`}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{literal = model.Literal{string = "ignored"}}}}
```

#### polymorphic in let binding

##### non-applied UnionPolymorphicRecursive

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"test"},
            term = model.Term{
              typeApplication = model.TypeApplicationTerm{
                body = model.Term{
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
                            domain = given model.Type{
                                literal = model.LiteralType{
                                  integer = model.IntegerType{
                                    `int32`}}},
                            body = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.literals.printInt32"}},
                                argument = model.Term{
                                  variable = model.Name{"i"}}}}}}}]}},
                type = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      application = model.ApplicationType{
                        function = model.Type{
                          variable = testTypes.testTypeUnionPolymorphicRecursiveName},
                        argument = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}}}},
                    codomain = model.Type{
                      literal = model.LiteralType{
                        `string`}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{variable = model.Name{"test"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"test"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"v1"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    typeApplication = model.TypeApplicationTerm{
                      body = model.Term{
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
                                  domain = given model.Type{
                                      literal = model.LiteralType{
                                        integer = model.IntegerType{
                                          `int32`}}},
                                  body = model.Term{
                                    application = model.Application{
                                      function = model.Term{
                                        variable = model.Name{"hydra.core.lib.literals.printInt32"}},
                                      argument = model.Term{
                                        variable = model.Name{"i"}}}}}}}]}},
                      type = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}},
                  argument = model.Term{
                    variable = model.Name{"v1"}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        variable = testTypes.testTypeUnionPolymorphicRecursiveName},
                      argument = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      `string`}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{variable = model.Name{"test"}}}}
```

##### applied UnionPolymorphicRecursive with int32

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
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
                  typeApplication = model.TypeApplicationTerm{
                    body = model.Term{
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
                                domain = given model.Type{
                                    literal = model.LiteralType{
                                      integer = model.IntegerType{
                                        `int32`}}},
                                body = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.literals.printInt32"}},
                                    argument = model.Term{
                                      variable = model.Name{"i"}}}}}}}]}},
                    type = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}},
                argument = model.Term{
                  typeApplication = model.TypeApplicationTerm{
                    body = model.Term{
                      inject = model.Injection{
                        typeName = testTypes.testTypeUnionPolymorphicRecursiveName,
                        field = model.Field{
                          name = model.Name{"value"},
                          term = model.Term{
                            literal = model.Literal{
                              integer = model.IntegerValue{
                                int32 = 42:int32}}}}}},
                    type = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{literal = model.LiteralType{`string`}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{variable = model.Name{"test"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"test"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                typeApplication = model.TypeApplicationTerm{
                  body = model.Term{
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
                              domain = given model.Type{
                                  literal = model.LiteralType{
                                    integer = model.IntegerType{
                                      `int32`}}},
                              body = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    variable = model.Name{"hydra.core.lib.literals.printInt32"}},
                                  argument = model.Term{
                                    variable = model.Name{"i"}}}}}}}]}},
                  type = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              argument = model.Term{
                typeApplication = model.TypeApplicationTerm{
                  body = model.Term{
                    inject = model.Injection{
                      typeName = testTypes.testTypeUnionPolymorphicRecursiveName,
                      field = model.Field{
                        name = model.Name{"value"},
                        term = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 42:int32}}}}}},
                  type = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{literal = model.LiteralType{`string`}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{variable = model.Name{"test"}}}}
```

##### applied UnionPolymorphicRecursive with int32 in lambda

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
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
                domain = given model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        variable = testTypes.testTypeUnionPolymorphicRecursiveName},
                      argument = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}},
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      typeApplication = model.TypeApplicationTerm{
                        body = model.Term{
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
                                    domain = given model.Type{
                                        literal = model.LiteralType{
                                          integer = model.IntegerType{
                                            `int32`}}},
                                    body = model.Term{
                                      application = model.Application{
                                        function = model.Term{
                                          variable = model.Name{"hydra.core.lib.literals.printInt32"}},
                                        argument = model.Term{
                                          variable = model.Name{"i"}}}}}}}]}},
                        type = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}}}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      application = model.ApplicationType{
                        function = model.Type{
                          variable = testTypes.testTypeUnionPolymorphicRecursiveName},
                        argument = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}}}},
                    codomain = model.Type{
                      literal = model.LiteralType{
                        `string`}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{variable = model.Name{"test"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"test"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x"},
              domain = given model.Type{
                  application = model.ApplicationType{
                    function = model.Type{
                      variable = testTypes.testTypeUnionPolymorphicRecursiveName},
                    argument = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}},
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    typeApplication = model.TypeApplicationTerm{
                      body = model.Term{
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
                                  domain = given model.Type{
                                      literal = model.LiteralType{
                                        integer = model.IntegerType{
                                          `int32`}}},
                                  body = model.Term{
                                    application = model.Application{
                                      function = model.Term{
                                        variable = model.Name{"hydra.core.lib.literals.printInt32"}},
                                      argument = model.Term{
                                        variable = model.Name{"i"}}}}}}}]}},
                      type = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}},
                  argument = model.Term{
                    variable = model.Name{"x"}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        variable = testTypes.testTypeUnionPolymorphicRecursiveName},
                      argument = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      `string`}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{variable = model.Name{"test"}}}}
```

##### applied generic UnionPolymorphicRecursive in lambda

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      typeLambda = model.TypeLambda{
        parameter = model.Name{"t0"},
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"test"},
                term = model.Term{
                  typeLambda = model.TypeLambda{
                    parameter = model.Name{"t1"},
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = given model.Type{
                            application = model.ApplicationType{
                              function = model.Type{
                                variable = testTypes.testTypeUnionPolymorphicRecursiveName},
                              argument = model.Type{
                                variable = model.Name{"t1"}}}},
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              typeApplication = model.TypeApplicationTerm{
                                body = model.Term{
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
                                            domain = given model.Type{
                                                variable = model.Name{"t1"}},
                                            body = model.Term{
                                              literal = model.Literal{
                                                string = "foo"}}}}}]}},
                                type = model.Type{
                                  variable = model.Name{"t1"}}}},
                            argument = model.Term{
                              variable = model.Name{"x"}}}}}}}},
                typeScheme = given model.TypeScheme{
                    variables = [model.Name{"t1"}],
                    body = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          application = model.ApplicationType{
                            function = model.Type{
                              variable = testTypes.testTypeUnionPolymorphicRecursiveName},
                            argument = model.Type{
                              variable = model.Name{"t1"}}}},
                        codomain = model.Type{
                          literal = model.LiteralType{
                            `string`}}}},
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
            body = model.Term{
              typeApplication = model.TypeApplicationTerm{
                body = model.Term{
                  variable = model.Name{"test"}},
                type = model.Type{
                  variable = model.Name{"t0"}}}}}}}})
expected: print.model.term
  model.Term{
    typeLambda = model.TypeLambda{
      parameter = model.Name{"t0"},
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"test"},
              term = model.Term{
                typeLambda = model.TypeLambda{
                  parameter = model.Name{"t1"},
                  body = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = given model.Type{
                          application = model.ApplicationType{
                            function = model.Type{
                              variable = testTypes.testTypeUnionPolymorphicRecursiveName},
                            argument = model.Type{
                              variable = model.Name{"t1"}}}},
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            typeApplication = model.TypeApplicationTerm{
                              body = model.Term{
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
                                          domain = given model.Type{
                                              variable = model.Name{"t1"}},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "foo"}}}}}]}},
                              type = model.Type{
                                variable = model.Name{"t1"}}}},
                          argument = model.Term{
                            variable = model.Name{"x"}}}}}}}},
              typeScheme = given model.TypeScheme{
                  variables = [model.Name{"t1"}],
                  body = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        application = model.ApplicationType{
                          function = model.Type{
                            variable = testTypes.testTypeUnionPolymorphicRecursiveName},
                          argument = model.Type{
                            variable = model.Name{"t1"}}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          `string`}}}},
                  constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
          body = model.Term{
            typeApplication = model.TypeApplicationTerm{
              body = model.Term{
                variable = model.Name{"test"}},
              type = model.Type{
                variable = model.Name{"t0"}}}}}}}}
```

#### Forced expansion in case statement branches

##### variable reference in case branch is expanded

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"handler"},
            term = model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    codomain = model.Type{
                      literal = model.LiteralType{
                        `string`}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          cases = model.CaseStatement{
            typeName = testTypes.testTypeUnionMonomorphicName,
            default = none⟨model.Term⟩,
            cases = [
              model.CaseAlternative{
                name = model.Name{"bool"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"ignored"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        string = "boolean value"}}}}},
              model.CaseAlternative{name = model.Name{"string"}, handler = model.Term{variable = model.Name{"handler"}}},
              model.CaseAlternative{
                name = model.Name{"unit"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"ignored"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        string = "unit value"}}}}}]}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"handler"},
          term = model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      `string`}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      `string`}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"v1"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            application = model.Application{
              function = model.Term{
                cases = model.CaseStatement{
                  typeName = testTypes.testTypeUnionMonomorphicName,
                  default = none⟨model.Term⟩,
                  cases = [
                    model.CaseAlternative{
                      name = model.Name{"bool"},
                      handler = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"ignored"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            literal = model.Literal{
                              string = "boolean value"}}}}},
                    model.CaseAlternative{
                      name = model.Name{"string"},
                      handler = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"v1"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            application = model.Application{
                              function = model.Term{
                                variable = model.Name{"handler"}},
                              argument = model.Term{
                                variable = model.Name{"v1"}}}}}}},
                    model.CaseAlternative{
                      name = model.Name{"unit"},
                      handler = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"ignored"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            literal = model.Literal{
                              string = "unit value"}}}}}]}},
              argument = model.Term{
                variable = model.Name{"v1"}}}}}}}}
```

##### bare primitive in case branch is expanded

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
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
                parameter = model.Name{"ignored"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    string = "boolean value"}}}}},
          model.CaseAlternative{
            name = model.Name{"string"},
            handler = model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}}},
          model.CaseAlternative{
            name = model.Name{"unit"},
            handler = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"ignored"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    string = "unit value"}}}}}]}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"v1"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        application = model.Application{
          function = model.Term{
            cases = model.CaseStatement{
              typeName = testTypes.testTypeUnionMonomorphicName,
              default = none⟨model.Term⟩,
              cases = [
                model.CaseAlternative{
                  name = model.Name{"bool"},
                  handler = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"ignored"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        literal = model.Literal{
                          string = "boolean value"}}}}},
                model.CaseAlternative{
                  name = model.Name{"string"},
                  handler = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"v1"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"hydra.core.lib.strings.toLower"}},
                          argument = model.Term{
                            variable = model.Name{"v1"}}}}}}},
                model.CaseAlternative{
                  name = model.Name{"unit"},
                  handler = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"ignored"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        literal = model.Literal{
                          string = "unit value"}}}}}]}},
          argument = model.Term{
            variable = model.Name{"v1"}}}}}}
```

##### variable reference outside case branch is not expanded

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"handler"},
            term = model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"handler"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"handler"},
          term = model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"handler"}}}}
```

##### bare primitive outside case branch is not expanded

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}})
expected: print.model.term model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}}
```

### Non-expansion of eliminations which produce functions

#### applied case statement

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      typeLambda = model.TypeLambda{
        parameter = model.Name{"t0"},
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"dir"},
            domain = given model.Type{
                variable = model.Name{"hydra.core.coders.CoderDirection"}},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"coder"},
                domain = given model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        application = model.ApplicationType{
                          function = model.Type{
                            variable = model.Name{"hydra.core.coders.Coder"}},
                          argument = model.Type{
                            variable = model.Name{"t0"}}}},
                      argument = model.Type{
                        variable = model.Name{"t0"}}}},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"cx"},
                    domain = given model.Type{
                        variable = model.Name{"hydra.core.typing.InferenceContext"}},
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"v1"},
                        domain = given model.Type{
                            variable = model.Name{"t0"}},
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
                                        domain = given model.Type{`unit`},
                                        body = model.Term{
                                          application = model.Application{
                                            function = model.Term{
                                              application = model.Application{
                                                function = model.Term{
                                                  application = model.Application{
                                                    function = model.Term{
                                                      typeApplication = model.TypeApplicationTerm{
                                                        body = model.Term{
                                                          typeApplication = model.TypeApplicationTerm{
                                                            body = model.Term{
                                                              project = model.Projection{
                                                                typeName = model.Name{"hydra.core.coders.Coder"},
                                                                fieldName = model.Name{"encode"}}},
                                                            type = model.Type{
                                                              variable = model.Name{"t0"}}}},
                                                        type = model.Type{
                                                          variable = model.Name{"t0"}}}},
                                                    argument = model.Term{
                                                      variable = model.Name{"coder"}}}},
                                                argument = model.Term{
                                                  variable = model.Name{"cx"}}}},
                                            argument = model.Term{
                                              variable = model.Name{"v1"}}}}}}},
                                  model.CaseAlternative{
                                    name = model.Name{"decode"},
                                    handler = model.Term{
                                      lambda = model.Lambda{
                                        parameter = model.Name{"_"},
                                        domain = given model.Type{`unit`},
                                        body = model.Term{
                                          application = model.Application{
                                            function = model.Term{
                                              application = model.Application{
                                                function = model.Term{
                                                  application = model.Application{
                                                    function = model.Term{
                                                      typeApplication = model.TypeApplicationTerm{
                                                        body = model.Term{
                                                          typeApplication = model.TypeApplicationTerm{
                                                            body = model.Term{
                                                              project = model.Projection{
                                                                typeName = model.Name{"hydra.core.coders.Coder"},
                                                                fieldName = model.Name{"decode"}}},
                                                            type = model.Type{
                                                              variable = model.Name{"t0"}}}},
                                                        type = model.Type{
                                                          variable = model.Name{"t0"}}}},
                                                    argument = model.Term{
                                                      variable = model.Name{"coder"}}}},
                                                argument = model.Term{
                                                  variable = model.Name{"cx"}}}},
                                            argument = model.Term{
                                              variable = model.Name{"v1"}}}}}}}]}},
                            argument = model.Term{
                              variable = model.Name{"dir"}}}}}}}}}}}}}})
expected: print.model.term
  model.Term{
    typeLambda = model.TypeLambda{
      parameter = model.Name{"t0"},
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"dir"},
          domain = given model.Type{
              variable = model.Name{"hydra.core.coders.CoderDirection"}},
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"coder"},
              domain = given model.Type{
                  application = model.ApplicationType{
                    function = model.Type{
                      application = model.ApplicationType{
                        function = model.Type{
                          variable = model.Name{"hydra.core.coders.Coder"}},
                        argument = model.Type{
                          variable = model.Name{"t0"}}}},
                    argument = model.Type{
                      variable = model.Name{"t0"}}}},
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"cx"},
                  domain = given model.Type{
                      variable = model.Name{"hydra.core.typing.InferenceContext"}},
                  body = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"v1"},
                      domain = given model.Type{
                          variable = model.Name{"t0"}},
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
                                      domain = given model.Type{`unit`},
                                      body = model.Term{
                                        application = model.Application{
                                          function = model.Term{
                                            application = model.Application{
                                              function = model.Term{
                                                application = model.Application{
                                                  function = model.Term{
                                                    typeApplication = model.TypeApplicationTerm{
                                                      body = model.Term{
                                                        typeApplication = model.TypeApplicationTerm{
                                                          body = model.Term{
                                                            project = model.Projection{
                                                              typeName = model.Name{"hydra.core.coders.Coder"},
                                                              fieldName = model.Name{"encode"}}},
                                                          type = model.Type{
                                                            variable = model.Name{"t0"}}}},
                                                      type = model.Type{
                                                        variable = model.Name{"t0"}}}},
                                                  argument = model.Term{
                                                    variable = model.Name{"coder"}}}},
                                              argument = model.Term{
                                                variable = model.Name{"cx"}}}},
                                          argument = model.Term{
                                            variable = model.Name{"v1"}}}}}}},
                                model.CaseAlternative{
                                  name = model.Name{"decode"},
                                  handler = model.Term{
                                    lambda = model.Lambda{
                                      parameter = model.Name{"_"},
                                      domain = given model.Type{`unit`},
                                      body = model.Term{
                                        application = model.Application{
                                          function = model.Term{
                                            application = model.Application{
                                              function = model.Term{
                                                application = model.Application{
                                                  function = model.Term{
                                                    typeApplication = model.TypeApplicationTerm{
                                                      body = model.Term{
                                                        typeApplication = model.TypeApplicationTerm{
                                                          body = model.Term{
                                                            project = model.Projection{
                                                              typeName = model.Name{"hydra.core.coders.Coder"},
                                                              fieldName = model.Name{"decode"}}},
                                                          type = model.Type{
                                                            variable = model.Name{"t0"}}}},
                                                      type = model.Type{
                                                        variable = model.Name{"t0"}}}},
                                                  argument = model.Term{
                                                    variable = model.Name{"coder"}}}},
                                              argument = model.Term{
                                                variable = model.Name{"cx"}}}},
                                          argument = model.Term{
                                            variable = model.Name{"v1"}}}}}}}]}},
                          argument = model.Term{
                            variable = model.Name{"dir"}}}}}}}}}}}}}}
```

#### applied projection

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. strings.concat2 "ETA ERROR: " "failed")
  (λresult:model.Term. print.model.term result)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          typeApplication = model.TypeApplicationTerm{
            body = model.Term{
              typeApplication = model.TypeApplicationTerm{
                body = model.Term{
                  typeApplication = model.TypeApplicationTerm{
                    body = model.Term{
                      project = model.Projection{
                        typeName = testTypes.testTypeTripleName,
                        fieldName = model.Name{"third"}}},
                    type = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}},
                type = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
            type = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    `string`}},
                codomain = model.Type{
                  literal = model.LiteralType{
                    `string`}}}}}},
        argument = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeTripleName,
            fields = [
              model.Field{
                name = model.Name{"first"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}},
              model.Field{
                name = model.Name{"second"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 137:int32}}}},
              model.Field{
                name = model.Name{"third"},
                term = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"s"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.strings.toLower"}},
                        argument = model.Term{
                          variable = model.Name{"s"}}}}}}}]}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        typeApplication = model.TypeApplicationTerm{
          body = model.Term{
            typeApplication = model.TypeApplicationTerm{
              body = model.Term{
                typeApplication = model.TypeApplicationTerm{
                  body = model.Term{
                    project = model.Projection{
                      typeName = testTypes.testTypeTripleName,
                      fieldName = model.Name{"third"}}},
                  type = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              type = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}},
          type = model.Type{
            function = model.FunctionType{
              domain = model.Type{
                literal = model.LiteralType{
                  `string`}},
              codomain = model.Type{
                literal = model.LiteralType{
                  `string`}}}}}},
      argument = model.Term{
        record = model.Record{
          typeName = testTypes.testTypeTripleName,
          fields = [
            model.Field{
              name = model.Name{"first"},
              term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}},
            model.Field{
              name = model.Name{"second"},
              term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 137:int32}}}},
            model.Field{
              name = model.Name{"third"},
              term = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"s"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"hydra.core.lib.strings.toLower"}},
                      argument = model.Term{
                        variable = model.Name{"s"}}}}}}}]}}}}
```
