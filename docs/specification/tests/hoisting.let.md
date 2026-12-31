<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.hoisting.let

Generated from the kernel test module `hydra.core.test.hoisting.let` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/hoisting/let.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.hoisting as hoisting
import hydra.core.lib.maps as maps
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.testing as testing
```

## hoistLet

### hoistLetBindings

#### nested let inside lambda: binding hoisted with lambda capture

```
actual: print.model.let
  (hoisting.hoistAllLetBindings
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"a"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"g"},
                      term = model.Term{
                        application = model.Application{
                          function = model.Term{
                            application = model.Application{
                              function = model.Term{
                                variable = model.Name{"hydra.core.lib.math.add"}},
                              argument = model.Term{
                                variable = model.Name{"a"}}}},
                          argument = model.Term{
                            literal = model.Literal{
                              integer = model.IntegerValue{
                                int32 = 1:int32}}}}},
                      typeScheme = none⟨model.TypeScheme⟩}],
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"hydra.core.lib.math.mul"}},
                          argument = model.Term{
                            variable = model.Name{"g"}}}},
                      argument = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 2:int32}}}}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        application = model.Application{
          function = model.Term{variable = model.Name{"f"}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 10:int32}}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"a"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.mul"}},
                    argument = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"f_g"}},
                        argument = model.Term{
                          variable = model.Name{"a"}}}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 2:int32}}}}}}},
        typeScheme = none⟨model.TypeScheme⟩},
      model.Binding{
        name = model.Name{"f_g"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"a"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.add"}},
                    argument = model.Term{
                      variable = model.Name{"a"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}}}}}},
        typeScheme = none⟨model.TypeScheme⟩}],
    body = model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"f"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 10:int32}}}}}}
```

#### type application: nested let outside lambda CAN be hoisted

```
actual: print.model.let
  (hoisting.hoistAllLetBindings
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            typeApplication = model.TypeApplicationTerm{
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"y"},
                      term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                      typeScheme = none⟨model.TypeScheme⟩}],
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
                            variable = model.Name{"y"}}}}}}}},
              type = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        application = model.Application{
          function = model.Term{variable = model.Name{"f"}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 10:int32}}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{
          typeApplication = model.TypeApplicationTerm{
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
                      variable = model.Name{"f_y"}}}}}},
            type = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}},
        typeScheme = none⟨model.TypeScheme⟩},
      model.Binding{
        name = model.Name{"f_y"},
        term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        typeScheme = none⟨model.TypeScheme⟩}],
    body = model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"f"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 10:int32}}}}}}
```

### hoistPolymorphicLetBindings

#### no polymorphic bindings: simple let unchanged

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{variable = model.Name{"x"}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"x"},
        term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{variable = model.Name{"x"}}}
```

#### no polymorphic bindings: multiple monomorphic bindings

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{literal = model.Literal{string = "hi"}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{literal = model.LiteralType{`string`}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"pair"}},
              argument = model.Term{
                variable = model.Name{"x"}}}},
          argument = model.Term{variable = model.Name{"y"}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"x"},
        term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"y"},
        term = model.Term{literal = model.Literal{string = "hi"}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{literal = model.LiteralType{`string`}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"pair"}},
            argument = model.Term{
              variable = model.Name{"x"}}}},
        argument = model.Term{variable = model.Name{"y"}}}}}
```

#### single polymorphic binding: already at top level

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"id"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x"},
              domain = none⟨model.Type⟩,
              body = model.Term{variable = model.Name{"x"}}}},
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"a"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"a"}},
                  codomain = model.Type{
                    variable = model.Name{"a"}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{variable = model.Name{"id"}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"id"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{variable = model.Name{"x"}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"a"}},
                codomain = model.Type{
                  variable = model.Name{"a"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"id"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}}}
```

#### polymorphic binding inside lambda: no capture

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"a"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"id"},
                      term = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"x"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{variable = model.Name{"x"}}}},
                      typeScheme = given model.TypeScheme{
                          variables = [model.Name{"b"}],
                          body = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                variable = model.Name{"b"}},
                              codomain = model.Type{
                                variable = model.Name{"b"}}}},
                          constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"id"}},
                      argument = model.Term{
                        variable = model.Name{"a"}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{variable = model.Name{"f"}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"a"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"f_id"}},
                argument = model.Term{
                  variable = model.Name{"a"}}}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"f_id"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"b"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"b"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"b"}},
                codomain = model.Type{
                  variable = model.Name{"b"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"f"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}}}
```

#### polymorphic binding captures lambda variable: wrapped in lambda

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"a"},
              domain = given model.Type{
                  literal = model.LiteralType{
                    `string`}},
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"g"},
                      term = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"x"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            application = model.Application{
                              function = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    variable = model.Name{"pair"}},
                                  argument = model.Term{
                                    variable = model.Name{"a"}}}},
                              argument = model.Term{
                                variable = model.Name{"x"}}}}}},
                      typeScheme = given model.TypeScheme{
                          variables = [model.Name{"b"}],
                          body = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                variable = model.Name{"b"}},
                              codomain = model.Type{
                                pair = model.PairType{
                                  first = model.Type{
                                    literal = model.LiteralType{
                                      `string`}},
                                  second = model.Type{
                                    variable = model.Name{"b"}}}}}},
                          constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"g"}},
                      argument = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 42:int32}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      `string`}},
                  codomain = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          `string`}},
                      second = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{variable = model.Name{"f"}},
          argument = model.Term{
            literal = model.Literal{
              string = "hello"}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"a"},
            domain = given model.Type{
                literal = model.LiteralType{
                  `string`}},
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"f_g"}},
                    argument = model.Term{
                      variable = model.Name{"a"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    `string`}},
                codomain = model.Type{
                  pair = model.PairType{
                    first = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    second = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"f_g"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"b"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"a"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      `string`}},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"pair"}},
                            argument = model.Term{
                              variable = model.Name{"a"}}}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"b"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    `string`}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"b"}},
                    codomain = model.Type{
                      pair = model.PairType{
                        first = model.Type{
                          literal = model.LiteralType{
                            `string`}},
                        second = model.Type{
                          variable = model.Name{"b"}}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"f"}},
        argument = model.Term{
          literal = model.Literal{
            string = "hello"}}}}}
```

#### polymorphic binding captures multiple lambda variables

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"a"},
              domain = given model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"b"},
                  domain = given model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}},
                  body = model.Term{
                    let = model.Let{
                      bindings = [
                        model.Binding{
                          name = model.Name{"g"},
                          term = model.Term{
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
                                            variable = model.Name{"triple"}},
                                          argument = model.Term{
                                            variable = model.Name{"a"}}}},
                                      argument = model.Term{
                                        variable = model.Name{"b"}}}},
                                  argument = model.Term{
                                    variable = model.Name{"x"}}}}}},
                          typeScheme = given model.TypeScheme{
                              variables = [model.Name{"c"}],
                              body = model.Type{
                                function = model.FunctionType{
                                  domain = model.Type{
                                    variable = model.Name{"c"}},
                                  codomain = model.Type{
                                    variable = model.Name{"c"}}}},
                              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"g"}},
                          argument = model.Term{
                            literal = model.Literal{
                              integer = model.IntegerValue{
                                int32 = 42:int32}}}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"f"}},
              argument = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 1:int32}}}}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 2:int32}}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"a"},
            domain = given model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"b"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"f_g"}},
                            argument = model.Term{
                              variable = model.Name{"a"}}}},
                        argument = model.Term{
                          variable = model.Name{"b"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 42:int32}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}},
                    codomain = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"f_g"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"c"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"a"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"b"},
                    domain = given model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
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
                                      variable = model.Name{"triple"}},
                                    argument = model.Term{
                                      variable = model.Name{"a"}}}},
                                argument = model.Term{
                                  variable = model.Name{"b"}}}},
                            argument = model.Term{
                              variable = model.Name{"x"}}}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"c"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}},
                    codomain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"c"}},
                        codomain = model.Type{
                          variable = model.Name{"c"}}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"f"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 2:int32}}}}}}
```

#### polymorphic binding captures some but not all lambda variables

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"a"},
              domain = given model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"b"},
                  domain = given model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}},
                  body = model.Term{
                    let = model.Let{
                      bindings = [
                        model.Binding{
                          name = model.Name{"g"},
                          term = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"x"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    application = model.Application{
                                      function = model.Term{
                                        variable = model.Name{"pair"}},
                                      argument = model.Term{
                                        variable = model.Name{"a"}}}},
                                  argument = model.Term{
                                    variable = model.Name{"x"}}}}}},
                          typeScheme = given model.TypeScheme{
                              variables = [model.Name{"c"}],
                              body = model.Type{
                                function = model.FunctionType{
                                  domain = model.Type{
                                    variable = model.Name{"c"}},
                                  codomain = model.Type{
                                    pair = model.PairType{
                                      first = model.Type{
                                        literal = model.LiteralType{
                                          integer = model.IntegerType{
                                            `int32`}}},
                                      second = model.Type{
                                        variable = model.Name{"c"}}}}}},
                              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"g"}},
                          argument = model.Term{
                            variable = model.Name{"b"}}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        pair = model.PairType{
                          first = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          second = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}}}}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"f"}},
              argument = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 1:int32}}}}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 2:int32}}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"a"},
            domain = given model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"b"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"f_g"}},
                        argument = model.Term{
                          variable = model.Name{"a"}}}},
                    argument = model.Term{
                      variable = model.Name{"b"}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}},
                    codomain = model.Type{
                      pair = model.PairType{
                        first = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}},
                        second = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"f_g"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"c"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"a"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"pair"}},
                            argument = model.Term{
                              variable = model.Name{"a"}}}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"c"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"c"}},
                    codomain = model.Type{
                      pair = model.PairType{
                        first = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}},
                        second = model.Type{
                          variable = model.Name{"c"}}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"f"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 2:int32}}}}}}
```

#### polymorphic binding captures both lambda-bound and let-bound variables

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"a"},
              domain = given model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"x"},
                      term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                      typeScheme = given model.TypeScheme{
                          variables = []⟨model.Name⟩,
                          body = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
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
                                    application = model.Application{
                                      function = model.Term{
                                        application = model.Application{
                                          function = model.Term{
                                            variable = model.Name{"hydra.core.lib.math.add"}},
                                          argument = model.Term{
                                            variable = model.Name{"a"}}}},
                                      argument = model.Term{
                                        variable = model.Name{"x"}}}}}},
                              argument = model.Term{
                                variable = model.Name{"y"}}}}}},
                      typeScheme = given model.TypeScheme{
                          variables = [model.Name{"b"}],
                          body = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                variable = model.Name{"b"}},
                              codomain = model.Type{
                                variable = model.Name{"b"}}}},
                          constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"g"}},
                      argument = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 42:int32}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{variable = model.Name{"f"}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 10:int32}}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"a"},
            domain = given model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}},
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    typeScheme = given model.TypeScheme{
                        variables = []⟨model.Name⟩,
                        body = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}},
                        constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"f_g"}},
                            argument = model.Term{
                              variable = model.Name{"a"}}}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 42:int32}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"f_g"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"b"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"a"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = given model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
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
                                  application = model.Application{
                                    function = model.Term{
                                      application = model.Application{
                                        function = model.Term{
                                          variable = model.Name{"hydra.core.lib.math.add"}},
                                        argument = model.Term{
                                          variable = model.Name{"a"}}}},
                                    argument = model.Term{
                                      variable = model.Name{"x"}}}}}},
                            argument = model.Term{
                              variable = model.Name{"y"}}}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"b"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}},
                    codomain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"b"}},
                        codomain = model.Type{
                          variable = model.Name{"b"}}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"f"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 10:int32}}}}}}
```

#### sibling polymorphic bindings inside lambda: one calls the other

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"wrapper"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"outer"},
              domain = given model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
              body = model.Term{
                let = model.Let{
                  bindings = [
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
                                    variable = model.Name{"outer"}}}},
                              argument = model.Term{
                                variable = model.Name{"y"}}}}}},
                      typeScheme = given model.TypeScheme{
                          variables = [model.Name{"a"}],
                          body = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                variable = model.Name{"a"}},
                              codomain = model.Type{
                                variable = model.Name{"a"}}}},
                          constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
                    model.Binding{
                      name = model.Name{"h"},
                      term = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"z"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            application = model.Application{
                              function = model.Term{
                                variable = model.Name{"g"}},
                              argument = model.Term{
                                variable = model.Name{"z"}}}}}},
                      typeScheme = given model.TypeScheme{
                          variables = [model.Name{"b"}],
                          body = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                variable = model.Name{"b"}},
                              codomain = model.Type{
                                variable = model.Name{"b"}}}},
                          constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"h"}},
                      argument = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 42:int32}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{variable = model.Name{"wrapper"}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 10:int32}}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"wrapper"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"outer"},
            domain = given model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}},
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"wrapper_h"}},
                    argument = model.Term{
                      variable = model.Name{"outer"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"wrapper_g"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"a"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"outer"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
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
                              variable = model.Name{"outer"}}}},
                        argument = model.Term{
                          variable = model.Name{"y"}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"a"}},
                    codomain = model.Type{
                      variable = model.Name{"a"}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"wrapper_h"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"b"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"outer"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"z"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"wrapper_g"}},
                            argument = model.Term{
                              variable = model.Name{"outer"}}}},
                        argument = model.Term{
                          variable = model.Name{"z"}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"b"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"b"}},
                    codomain = model.Type{
                      variable = model.Name{"b"}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"wrapper"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 10:int32}}}}}}
```

#### sibling polymorphic bindings inside lambda: h passes its own args to g

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"wrapper"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"outer"},
              domain = given model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"g"},
                      term = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"v"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"t"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    application = model.Application{
                                      function = model.Term{
                                        variable = model.Name{"hydra.core.lib.math.add"}},
                                      argument = model.Term{
                                        variable = model.Name{"outer"}}}},
                                  argument = model.Term{
                                    application = model.Application{
                                      function = model.Term{
                                        application = model.Application{
                                          function = model.Term{
                                            variable = model.Name{"hydra.core.lib.math.add"}},
                                          argument = model.Term{
                                            variable = model.Name{"v"}}}},
                                      argument = model.Term{
                                        variable = model.Name{"t"}}}}}}}}}},
                      typeScheme = given model.TypeScheme{
                          variables = [model.Name{"a"}],
                          body = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                variable = model.Name{"a"}},
                              codomain = model.Type{
                                function = model.FunctionType{
                                  domain = model.Type{
                                    variable = model.Name{"a"}},
                                  codomain = model.Type{
                                    variable = model.Name{"a"}}}}}},
                          constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
                    model.Binding{
                      name = model.Name{"h"},
                      term = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"v"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"t"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    application = model.Application{
                                      function = model.Term{
                                        variable = model.Name{"g"}},
                                      argument = model.Term{
                                        variable = model.Name{"v"}}}},
                                  argument = model.Term{
                                    variable = model.Name{"t"}}}}}}}},
                      typeScheme = given model.TypeScheme{
                          variables = [model.Name{"b"}],
                          body = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                variable = model.Name{"b"}},
                              codomain = model.Type{
                                function = model.FunctionType{
                                  domain = model.Type{
                                    variable = model.Name{"b"}},
                                  codomain = model.Type{
                                    variable = model.Name{"b"}}}}}},
                          constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"h"}},
                          argument = model.Term{
                            literal = model.Literal{
                              integer = model.IntegerValue{
                                int32 = 1:int32}}}}},
                      argument = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 2:int32}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{variable = model.Name{"wrapper"}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 10:int32}}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"wrapper"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"outer"},
            domain = given model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}},
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"wrapper_h"}},
                        argument = model.Term{
                          variable = model.Name{"outer"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 2:int32}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"wrapper_g"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"a"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"outer"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"v"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"t"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"hydra.core.lib.math.add"}},
                                argument = model.Term{
                                  variable = model.Name{"outer"}}}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.math.add"}},
                                    argument = model.Term{
                                      variable = model.Name{"v"}}}},
                                argument = model.Term{
                                  variable = model.Name{"t"}}}}}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"a"}},
                    codomain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"a"}},
                        codomain = model.Type{
                          variable = model.Name{"a"}}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"wrapper_h"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"b"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"outer"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"v"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"t"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"wrapper_g"}},
                                    argument = model.Term{
                                      variable = model.Name{"outer"}}}},
                                argument = model.Term{
                                  variable = model.Name{"v"}}}},
                            argument = model.Term{
                              variable = model.Name{"t"}}}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"b"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"b"}},
                    codomain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"b"}},
                        codomain = model.Type{
                          variable = model.Name{"b"}}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"wrapper"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 10:int32}}}}}}
```

#### untyped binding: not hoisted

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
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
              term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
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
                variable = model.Name{"y"}}}}}}})
expected: print.model.let
  model.Let{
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
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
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
              variable = model.Name{"y"}}}}}}}
```

#### no name collision: distinct names after unshadowing

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"id"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x"},
              domain = none⟨model.Type⟩,
              body = model.Term{variable = model.Name{"x"}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"a"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"id2"},
                      term = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"y"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{variable = model.Name{"y"}}}},
                      typeScheme = given model.TypeScheme{
                          variables = [model.Name{"b"}],
                          body = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                variable = model.Name{"b"}},
                              codomain = model.Type{
                                variable = model.Name{"b"}}}},
                          constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"id2"}},
                      argument = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"id"}},
                          argument = model.Term{
                            variable = model.Name{"a"}}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{variable = model.Name{"f"}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"id"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{variable = model.Name{"x"}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"a"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"f_id2"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"id"}},
                    argument = model.Term{
                      variable = model.Name{"a"}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"f_id2"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"b"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"y"}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"b"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"b"}},
                codomain = model.Type{
                  variable = model.Name{"b"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"f"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}}}
```

#### nested polymorphic binding calls enclosing polymorphic binding

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"wrapper"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"outer"},
              domain = given model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"g"},
                      term = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"y"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{variable = model.Name{"y"}}}},
                      typeScheme = given model.TypeScheme{
                          variables = [model.Name{"a"}],
                          body = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                variable = model.Name{"a"}},
                              codomain = model.Type{
                                variable = model.Name{"a"}}}},
                          constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                  body = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"inner"},
                      domain = given model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}},
                      body = model.Term{
                        let = model.Let{
                          bindings = [
                            model.Binding{
                              name = model.Name{"h"},
                              term = model.Term{
                                lambda = model.Lambda{
                                  parameter = model.Name{"z"},
                                  domain = none⟨model.Type⟩,
                                  body = model.Term{
                                    application = model.Application{
                                      function = model.Term{
                                        variable = model.Name{"g"}},
                                      argument = model.Term{
                                        variable = model.Name{"z"}}}}}},
                              typeScheme = given model.TypeScheme{
                                  variables = [model.Name{"b"}],
                                  body = model.Type{
                                    function = model.FunctionType{
                                      domain = model.Type{
                                        variable = model.Name{"b"}},
                                      codomain = model.Type{
                                        variable = model.Name{"b"}}}},
                                  constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                          body = model.Term{
                            application = model.Application{
                              function = model.Term{
                                variable = model.Name{"h"}},
                              argument = model.Term{
                                literal = model.Literal{
                                  integer = model.IntegerValue{
                                    int32 = 42:int32}}}}}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"wrapper"}},
              argument = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 10:int32}}}}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 20:int32}}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"wrapper"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"outer"},
            domain = given model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"inner"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"wrapper_h"}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 42:int32}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}},
                    codomain = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"wrapper_g"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"a"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"y"}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"a"}},
                codomain = model.Type{
                  variable = model.Name{"a"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"wrapper_h"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"b"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"z"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"wrapper_g"}},
                    argument = model.Term{
                      variable = model.Name{"z"}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"b"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"b"}},
                codomain = model.Type{
                  variable = model.Name{"b"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"wrapper"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 10:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 20:int32}}}}}}
```

#### polymorphic binding captures monomorphic sibling in same let

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"wrapper"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"left"},
              domain = given model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"right"},
                  domain = given model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}},
                  body = model.Term{
                    let = model.Let{
                      bindings = [
                        model.Binding{
                          name = model.Name{"sleft"},
                          term = model.Term{
                            application = model.Application{
                              function = model.Term{variable = model.Name{"f"}},
                              argument = model.Term{variable = model.Name{"left"}}}},
                          typeScheme = given model.TypeScheme{
                              variables = []⟨model.Name⟩,
                              body = model.Type{
                                literal = model.LiteralType{
                                  integer = model.IntegerType{
                                    `int32`}}},
                              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
                        model.Binding{
                          name = model.Name{"sright"},
                          term = model.Term{
                            application = model.Application{
                              function = model.Term{variable = model.Name{"f"}},
                              argument = model.Term{variable = model.Name{"right"}}}},
                          typeScheme = given model.TypeScheme{
                              variables = []⟨model.Name⟩,
                              body = model.Type{
                                literal = model.LiteralType{
                                  integer = model.IntegerType{
                                    `int32`}}},
                              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
                        model.Binding{
                          name = model.Name{"cannotUnify"},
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
                                        variable = model.Name{"sleft"}}}},
                                  argument = model.Term{
                                    application = model.Application{
                                      function = model.Term{
                                        application = model.Application{
                                          function = model.Term{
                                            variable = model.Name{"hydra.core.lib.math.add"}},
                                          argument = model.Term{
                                            variable = model.Name{"sright"}}}},
                                      argument = model.Term{
                                        variable = model.Name{"x"}}}}}}}},
                          typeScheme = given model.TypeScheme{
                              variables = [model.Name{"a"}],
                              body = model.Type{
                                function = model.FunctionType{
                                  domain = model.Type{
                                    variable = model.Name{"a"}},
                                  codomain = model.Type{
                                    variable = model.Name{"a"}}}},
                              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"cannotUnify"}},
                          argument = model.Term{
                            literal = model.Literal{
                              integer = model.IntegerValue{
                                int32 = 42:int32}}}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"wrapper"}},
              argument = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 1:int32}}}}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 2:int32}}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"wrapper"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"left"},
            domain = given model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"right"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                body = model.Term{
                  let = model.Let{
                    bindings = [
                      model.Binding{
                        name = model.Name{"sleft"},
                        term = model.Term{
                          application = model.Application{
                            function = model.Term{variable = model.Name{"f"}},
                            argument = model.Term{variable = model.Name{"left"}}}},
                        typeScheme = given model.TypeScheme{
                            variables = []⟨model.Name⟩,
                            body = model.Type{
                              literal = model.LiteralType{
                                integer = model.IntegerType{
                                  `int32`}}},
                            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
                      model.Binding{
                        name = model.Name{"sright"},
                        term = model.Term{
                          application = model.Application{
                            function = model.Term{variable = model.Name{"f"}},
                            argument = model.Term{variable = model.Name{"right"}}}},
                        typeScheme = given model.TypeScheme{
                            variables = []⟨model.Name⟩,
                            body = model.Type{
                              literal = model.LiteralType{
                                integer = model.IntegerType{
                                  `int32`}}},
                            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"wrapper_cannotUnify"}},
                                argument = model.Term{
                                  variable = model.Name{"sleft"}}}},
                            argument = model.Term{
                              variable = model.Name{"sright"}}}},
                        argument = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 42:int32}}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}},
                    codomain = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"wrapper_cannotUnify"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"a"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"sleft"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"sright"},
                    domain = given model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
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
                                  variable = model.Name{"sleft"}}}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"hydra.core.lib.math.add"}},
                                    argument = model.Term{
                                      variable = model.Name{"sright"}}}},
                                argument = model.Term{
                                  variable = model.Name{"x"}}}}}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}},
                    codomain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"a"}},
                        codomain = model.Type{
                          variable = model.Name{"a"}}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"wrapper"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 2:int32}}}}}}
```

#### nested lets: poly binding references poly sibling from outer let

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"wrapper"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"left"},
              domain = given model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"sleft"},
                      term = model.Term{variable = model.Name{"left"}},
                      typeScheme = given model.TypeScheme{
                          variables = []⟨model.Name⟩,
                          body = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                  body = model.Term{
                    let = model.Let{
                      bindings = [
                        model.Binding{
                          name = model.Name{"cannotUnify"},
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
                                        variable = model.Name{"sleft"}}}},
                                  argument = model.Term{
                                    variable = model.Name{"x"}}}}}},
                          typeScheme = given model.TypeScheme{
                              variables = [model.Name{"a"}],
                              body = model.Type{
                                function = model.FunctionType{
                                  domain = model.Type{
                                    variable = model.Name{"a"}},
                                  codomain = model.Type{
                                    variable = model.Name{"a"}}}},
                              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                      body = model.Term{
                        let = model.Let{
                          bindings = [
                            model.Binding{
                              name = model.Name{"joinList"},
                              term = model.Term{
                                lambda = model.Lambda{
                                  parameter = model.Name{"y"},
                                  domain = none⟨model.Type⟩,
                                  body = model.Term{
                                    application = model.Application{
                                      function = model.Term{
                                        variable = model.Name{"cannotUnify"}},
                                      argument = model.Term{
                                        variable = model.Name{"y"}}}}}},
                              typeScheme = given model.TypeScheme{
                                  variables = [model.Name{"b"}],
                                  body = model.Type{
                                    function = model.FunctionType{
                                      domain = model.Type{
                                        variable = model.Name{"b"}},
                                      codomain = model.Type{
                                        variable = model.Name{"b"}}}},
                                  constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                          body = model.Term{
                            application = model.Application{
                              function = model.Term{
                                variable = model.Name{"joinList"}},
                              argument = model.Term{
                                literal = model.Literal{
                                  integer = model.IntegerValue{
                                    int32 = 42:int32}}}}}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{variable = model.Name{"wrapper"}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 1:int32}}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"wrapper"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"left"},
            domain = given model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}},
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"sleft"},
                    term = model.Term{variable = model.Name{"left"}},
                    typeScheme = given model.TypeScheme{
                        variables = []⟨model.Name⟩,
                        body = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}},
                        constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"wrapper_joinList"}},
                        argument = model.Term{
                          variable = model.Name{"sleft"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 42:int32}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"wrapper_cannotUnify"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"a"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"sleft"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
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
                              variable = model.Name{"sleft"}}}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"a"}},
                    codomain = model.Type{
                      variable = model.Name{"a"}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"wrapper_joinList"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"b"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"sleft"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"y"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"wrapper_cannotUnify"}},
                            argument = model.Term{
                              variable = model.Name{"sleft"}}}},
                        argument = model.Term{
                          variable = model.Name{"y"}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"b"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"b"}},
                    codomain = model.Type{
                      variable = model.Name{"b"}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"wrapper"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 1:int32}}}}}}
```

#### captured variable with unknown type: augment still wraps (#717)

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"wrapper"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                let = model.Let{
                  bindings = [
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
                                    variable = model.Name{"x"}}}},
                              argument = model.Term{
                                variable = model.Name{"y"}}}}}},
                      typeScheme = given model.TypeScheme{
                          variables = [model.Name{"a"}],
                          body = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                variable = model.Name{"a"}},
                              codomain = model.Type{
                                variable = model.Name{"a"}}}},
                          constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                  body = model.Term{
                    let = model.Let{
                      bindings = [
                        model.Binding{
                          name = model.Name{"h"},
                          term = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"z"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    variable = model.Name{"g"}},
                                  argument = model.Term{
                                    variable = model.Name{"z"}}}}}},
                          typeScheme = given model.TypeScheme{
                              variables = [model.Name{"b"}],
                              body = model.Type{
                                function = model.FunctionType{
                                  domain = model.Type{
                                    variable = model.Name{"b"}},
                                  codomain = model.Type{
                                    variable = model.Name{"b"}}}},
                              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"h"}},
                          argument = model.Term{
                            literal = model.Literal{
                              integer = model.IntegerValue{
                                int32 = 42:int32}}}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{variable = model.Name{"wrapper"}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 1:int32}}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"wrapper"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"wrapper_h"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"wrapper_g"},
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
                          variable = model.Name{"hydra.core.lib.math.add"}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      variable = model.Name{"y"}}}}}}}},
        typeScheme = none⟨model.TypeScheme⟩},
      model.Binding{
        name = model.Name{"wrapper_h"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"b"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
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
                              variable = model.Name{"wrapper_g"}},
                            argument = model.Term{
                              variable = model.Name{"x"}}}},
                        argument = model.Term{
                          variable = model.Name{"z"}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"b"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"b"}},
                codomain = model.Type{
                  variable = model.Name{"b"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"wrapper"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 1:int32}}}}}}
```

#### polymorphic binding with pair: type applications preserved

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"b"},
              domain = given model.Type{
                  wrap = model.Type{
                    literal = model.LiteralType{
                      `string`}}},
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"init"},
                      term = model.Term{
                        typeLambda = model.TypeLambda{
                          parameter = model.Name{"t0"},
                          body = model.Term{
                            typeApplication = model.TypeApplicationTerm{
                              body = model.Term{
                                typeApplication = model.TypeApplicationTerm{
                                  body = model.Term{
                                    pair = (
                                        model.Term{
                                          typeApplication = model.TypeApplicationTerm{
                                            body = model.Term{list = []⟨model.Term⟩},
                                            type = model.Type{variable = model.Name{"t0"}}}},
                                        model.Term{
                                          application = model.Application{
                                            function = model.Term{variable = model.Name{"singleton"}},
                                            argument = model.Term{variable = model.Name{"b"}}}})⟨model.Term⟩⟨model.Term⟩},
                                  type = model.Type{
                                    list = model.Type{
                                      variable = model.Name{"t0"}}}}},
                              type = model.Type{
                                set = model.Type{
                                  wrap = model.Type{
                                    literal = model.LiteralType{
                                      `string`}}}}}}}},
                      typeScheme = given model.TypeScheme{
                          variables = [model.Name{"t0"}],
                          body = model.Type{
                            pair = model.PairType{
                              first = model.Type{
                                list = model.Type{
                                  variable = model.Name{"t0"}}},
                              second = model.Type{
                                set = model.Type{
                                  wrap = model.Type{
                                    literal = model.LiteralType{
                                      `string`}}}}}},
                          constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                  body = model.Term{
                    variable = model.Name{"init"}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    wrap = model.Type{
                      literal = model.LiteralType{
                        `string`}}},
                  codomain = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        list = model.Type{
                          variable = model.Name{"t0"}}},
                      second = model.Type{
                        set = model.Type{
                          wrap = model.Type{
                            literal = model.LiteralType{
                              `string`}}}}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{variable = model.Name{"f"}},
          argument = model.Term{variable = model.Name{"name_x"}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"b"},
            domain = given model.Type{
                wrap = model.Type{
                  literal = model.LiteralType{
                    `string`}}},
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"f_init"}},
                argument = model.Term{
                  variable = model.Name{"b"}}}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  wrap = model.Type{
                    literal = model.LiteralType{
                      `string`}}},
                codomain = model.Type{
                  pair = model.PairType{
                    first = model.Type{
                      list = model.Type{
                        variable = model.Name{"t0"}}},
                    second = model.Type{
                      set = model.Type{
                        wrap = model.Type{
                          literal = model.LiteralType{
                            `string`}}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"f_init"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"t0"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"b"},
                domain = given model.Type{
                    wrap = model.Type{
                      literal = model.LiteralType{
                        `string`}}},
                body = model.Term{
                  typeApplication = model.TypeApplicationTerm{
                    body = model.Term{
                      typeApplication = model.TypeApplicationTerm{
                        body = model.Term{
                          pair = (
                              model.Term{
                                typeApplication = model.TypeApplicationTerm{
                                  body = model.Term{list = []⟨model.Term⟩},
                                  type = model.Type{variable = model.Name{"t0"}}}},
                              model.Term{
                                application = model.Application{
                                  function = model.Term{variable = model.Name{"singleton"}},
                                  argument = model.Term{variable = model.Name{"b"}}}})⟨model.Term⟩⟨model.Term⟩},
                        type = model.Type{
                          list = model.Type{
                            variable = model.Name{"t0"}}}}},
                    type = model.Type{
                      set = model.Type{
                        wrap = model.Type{
                          literal = model.LiteralType{
                            `string`}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"t0"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  wrap = model.Type{
                    literal = model.LiteralType{
                      `string`}}},
                codomain = model.Type{
                  pair = model.PairType{
                    first = model.Type{
                      list = model.Type{
                        variable = model.Name{"t0"}}},
                    second = model.Type{
                      set = model.Type{
                        wrap = model.Type{
                          literal = model.LiteralType{
                            `string`}}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"f"}},
        argument = model.Term{variable = model.Name{"name_x"}}}}}
```

#### monomorphic binding captures type vars: replacement includes type applications

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            typeLambda = model.TypeLambda{
              parameter = model.Name{"a"},
              body = model.Term{
                typeLambda = model.TypeLambda{
                  parameter = model.Name{"b"},
                  body = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = given model.Type{
                          variable = model.Name{"a"}},
                      body = model.Term{
                        let = model.Let{
                          bindings = [
                            model.Binding{
                              name = model.Name{"q"},
                              term = model.Term{
                                lambda = model.Lambda{
                                  parameter = model.Name{"y"},
                                  domain = given model.Type{variable = model.Name{"a"}},
                                  body = model.Term{
                                    application = model.Application{
                                      function = model.Term{
                                        variable = model.Name{"g"}},
                                      argument = model.Term{
                                        variable = model.Name{"y"}}}}}},
                              typeScheme = given model.TypeScheme{
                                  variables = []⟨model.Name⟩,
                                  body = model.Type{
                                    function = model.FunctionType{
                                      domain = model.Type{
                                        variable = model.Name{"a"}},
                                      codomain = model.Type{
                                        variable = model.Name{"b"}}}},
                                  constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                          body = model.Term{
                            application = model.Application{
                              function = model.Term{
                                variable = model.Name{"q"}},
                              argument = model.Term{
                                variable = model.Name{"x"}}}}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"a"}, model.Name{"b"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"a"}},
                  codomain = model.Type{
                    variable = model.Name{"b"}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{variable = model.Name{"f"}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"a"},
            body = model.Term{
              typeLambda = model.TypeLambda{
                parameter = model.Name{"b"},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = given model.Type{
                        variable = model.Name{"a"}},
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          typeApplication = model.TypeApplicationTerm{
                            body = model.Term{
                              typeApplication = model.TypeApplicationTerm{
                                body = model.Term{
                                  variable = model.Name{"f_q"}},
                                type = model.Type{
                                  variable = model.Name{"a"}}}},
                            type = model.Type{
                              variable = model.Name{"b"}}}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"a"}, model.Name{"b"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"a"}},
                codomain = model.Type{
                  variable = model.Name{"b"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"f_q"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"a"},
            body = model.Term{
              typeLambda = model.TypeLambda{
                parameter = model.Name{"b"},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"y"},
                    domain = given model.Type{
                        variable = model.Name{"a"}},
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"g"}},
                        argument = model.Term{
                          variable = model.Name{"y"}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"a"}, model.Name{"b"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"a"}},
                codomain = model.Type{
                  variable = model.Name{"b"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{variable = model.Name{"f"}}}
```

### hoistPolymorphicTypeParameters

#### nested function types: all type variables must be declared

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"choose"},
                  term = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"forLeft"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"forRight"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"e"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    variable = model.Name{"forLeft"}},
                                  argument = model.Term{
                                    variable = model.Name{"e"}}}}}}}}}},
                  typeScheme = given model.TypeScheme{
                      variables = [model.Name{"t0"}, model.Name{"t1"}, model.Name{"t2"}],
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
                                    variable = model.Name{"t1"}}}},
                              codomain = model.Type{
                                function = model.FunctionType{
                                  domain = model.Type{
                                    variable = model.Name{"t0"}},
                                  codomain = model.Type{
                                    variable = model.Name{"t1"}}}}}}}},
                      constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
              body = model.Term{variable = model.Name{"choose"}}}},
          typeScheme = given model.TypeScheme{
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
                          integer = model.IntegerType{
                            `int32`}}}}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            literal = model.LiteralType{
                              `boolean`}},
                          codomain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}}}},
                      codomain = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            literal = model.LiteralType{
                              `string`}},
                          codomain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}}}}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{variable = model.Name{"f"}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{variable = model.Name{"f_choose"}},
        typeScheme = given model.TypeScheme{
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
                        integer = model.IntegerType{
                          `int32`}}}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          literal = model.LiteralType{
                            `boolean`}},
                        codomain = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}}}},
                    codomain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          literal = model.LiteralType{
                            `string`}},
                        codomain = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"f_choose"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"t0"},
            body = model.Term{
              typeLambda = model.TypeLambda{
                parameter = model.Name{"t1"},
                body = model.Term{
                  typeLambda = model.TypeLambda{
                    parameter = model.Name{"t2"},
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"forLeft"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"forRight"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"e"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"forLeft"}},
                                    argument = model.Term{
                                      variable = model.Name{"e"}}}}}}}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"t0"}, model.Name{"t1"}, model.Name{"t2"}],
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
                          variable = model.Name{"t1"}}}},
                    codomain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"t0"}},
                        codomain = model.Type{
                          variable = model.Name{"t1"}}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{variable = model.Name{"f"}}}
```

#### type variable in return position only

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"returnT"},
                  term = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"unit"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{variable = model.Name{"undefined"}}}},
                  typeScheme = given model.TypeScheme{
                      variables = [model.Name{"t"}],
                      body = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            `unit`},
                          codomain = model.Type{
                            variable = model.Name{"t"}}}},
                      constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
              body = model.Term{variable = model.Name{"returnT"}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    `unit`},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{variable = model.Name{"f"}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{variable = model.Name{"f_returnT"}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  `unit`},
                codomain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"f_returnT"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"t"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"unit"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"undefined"}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"t"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  `unit`},
                codomain = model.Type{
                  variable = model.Name{"t"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{variable = model.Name{"f"}}}
```

#### type variables in deeply nested generics

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"nested"},
                  term = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{variable = model.Name{"undefined"}}}},
                  typeScheme = given model.TypeScheme{
                      variables = [model.Name{"t0"}, model.Name{"t1"}, model.Name{"t2"}],
                      body = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            pair = model.PairType{
                              first = model.Type{
                                pair = model.PairType{
                                  first = model.Type{
                                    variable = model.Name{"t0"}},
                                  second = model.Type{
                                    variable = model.Name{"t1"}}}},
                              second = model.Type{
                                variable = model.Name{"t2"}}}},
                          codomain = model.Type{
                            variable = model.Name{"t0"}}}},
                      constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
              body = model.Term{variable = model.Name{"nested"}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        pair = model.PairType{
                          first = model.Type{
                            literal = model.LiteralType{
                              `string`}},
                          second = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}}}},
                      second = model.Type{
                        literal = model.LiteralType{
                          `boolean`}}}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      `string`}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{variable = model.Name{"f"}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{variable = model.Name{"f_nested"}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  pair = model.PairType{
                    first = model.Type{
                      pair = model.PairType{
                        first = model.Type{
                          literal = model.LiteralType{
                            `string`}},
                        second = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}}}},
                    second = model.Type{
                      literal = model.LiteralType{
                        `boolean`}}}},
                codomain = model.Type{
                  literal = model.LiteralType{
                    `string`}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"f_nested"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"t0"},
            body = model.Term{
              typeLambda = model.TypeLambda{
                parameter = model.Name{"t1"},
                body = model.Term{
                  typeLambda = model.TypeLambda{
                    parameter = model.Name{"t2"},
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          variable = model.Name{"undefined"}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"t0"}, model.Name{"t1"}, model.Name{"t2"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  pair = model.PairType{
                    first = model.Type{
                      pair = model.PairType{
                        first = model.Type{
                          variable = model.Name{"t0"}},
                        second = model.Type{
                          variable = model.Name{"t1"}}}},
                    second = model.Type{
                      variable = model.Name{"t2"}}}},
                codomain = model.Type{
                  variable = model.Name{"t0"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{variable = model.Name{"f"}}}
```

#### multiple bindings with overlapping type variable names

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"outer"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"id1"},
                  term = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{variable = model.Name{"x"}}}},
                  typeScheme = given model.TypeScheme{
                      variables = [model.Name{"t"}],
                      body = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            variable = model.Name{"t"}},
                          codomain = model.Type{
                            variable = model.Name{"t"}}}},
                      constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
                model.Binding{
                  name = model.Name{"id2"},
                  term = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"y"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{variable = model.Name{"y"}}}},
                  typeScheme = given model.TypeScheme{
                      variables = [model.Name{"t"}],
                      body = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            variable = model.Name{"t"}},
                          codomain = model.Type{
                            variable = model.Name{"t"}}}},
                      constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"pair"}},
                      argument = model.Term{
                        variable = model.Name{"id1"}}}},
                  argument = model.Term{
                    variable = model.Name{"id2"}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                pair = model.PairType{
                  first = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}},
                  second = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          `string`}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          `string`}}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{variable = model.Name{"outer"}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"outer"},
        term = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"pair"}},
                argument = model.Term{
                  variable = model.Name{"outer_id1"}}}},
            argument = model.Term{
              variable = model.Name{"outer_id2"}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              pair = model.PairType{
                first = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}},
                    codomain = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}},
                second = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    codomain = model.Type{
                      literal = model.LiteralType{
                        `string`}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"outer_id1"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"t"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"t"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"t"}},
                codomain = model.Type{
                  variable = model.Name{"t"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"outer_id2"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"t"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"y"}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"t"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"t"}},
                codomain = model.Type{
                  variable = model.Name{"t"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{variable = model.Name{"outer"}}}
```

#### captured variable with type parameters

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"a"},
              domain = given model.Type{
                  literal = model.LiteralType{
                    `string`}},
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"g"},
                      term = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"x"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            application = model.Application{
                              function = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    variable = model.Name{"pair"}},
                                  argument = model.Term{
                                    variable = model.Name{"a"}}}},
                              argument = model.Term{
                                variable = model.Name{"x"}}}}}},
                      typeScheme = given model.TypeScheme{
                          variables = [model.Name{"t"}],
                          body = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                variable = model.Name{"t"}},
                              codomain = model.Type{
                                pair = model.PairType{
                                  first = model.Type{
                                    literal = model.LiteralType{
                                      `string`}},
                                  second = model.Type{
                                    variable = model.Name{"t"}}}}}},
                          constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"g"}},
                      argument = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 42:int32}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      `string`}},
                  codomain = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          `string`}},
                      second = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{variable = model.Name{"f"}},
          argument = model.Term{
            literal = model.Literal{
              string = "hello"}}}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"a"},
            domain = given model.Type{
                literal = model.LiteralType{
                  `string`}},
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"f_g"}},
                    argument = model.Term{
                      variable = model.Name{"a"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    `string`}},
                codomain = model.Type{
                  pair = model.PairType{
                    first = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    second = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"f_g"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"t"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"a"},
                domain = given model.Type{
                    literal = model.LiteralType{
                      `string`}},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"pair"}},
                            argument = model.Term{
                              variable = model.Name{"a"}}}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"t"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    `string`}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"t"}},
                    codomain = model.Type{
                      pair = model.PairType{
                        first = model.Type{
                          literal = model.LiteralType{
                            `string`}},
                        second = model.Type{
                          variable = model.Name{"t"}}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"f"}},
        argument = model.Term{
          literal = model.Literal{
            string = "hello"}}}}}
```

#### short type variable names are treated as type parameters

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"g"},
                  term = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"s"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"t"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            variable = model.Name{"undefined"}}}}}},
                  typeScheme = given model.TypeScheme{
                      variables = [model.Name{"s"}, model.Name{"t"}, model.Name{"v"}],
                      body = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            variable = model.Name{"s"}},
                          codomain = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                variable = model.Name{"t"}},
                              codomain = model.Type{
                                variable = model.Name{"v"}}}}}},
                      constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
              body = model.Term{variable = model.Name{"g"}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          `string`}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          `boolean`}}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{variable = model.Name{"f"}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{variable = model.Name{"f_g"}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    codomain = model.Type{
                      literal = model.LiteralType{
                        `boolean`}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"f_g"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"s"},
            body = model.Term{
              typeLambda = model.TypeLambda{
                parameter = model.Name{"t"},
                body = model.Term{
                  typeLambda = model.TypeLambda{
                    parameter = model.Name{"v"},
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"s"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"t"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              variable = model.Name{"undefined"}}}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"s"}, model.Name{"t"}, model.Name{"v"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"s"}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"t"}},
                    codomain = model.Type{
                      variable = model.Name{"v"}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{variable = model.Name{"f"}}}
```

#### numbered type variables like t0 t1 t2

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"g"},
                  term = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"y"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            variable = model.Name{"undefined"}}}}}},
                  typeScheme = given model.TypeScheme{
                      variables = [model.Name{"t0"}, model.Name{"t1"}, model.Name{"t2"}],
                      body = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            variable = model.Name{"t0"}},
                          codomain = model.Type{
                            function = model.FunctionType{
                              domain = model.Type{
                                variable = model.Name{"t1"}},
                              codomain = model.Type{
                                variable = model.Name{"t2"}}}}}},
                      constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
              body = model.Term{variable = model.Name{"g"}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          `string`}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          `boolean`}}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{variable = model.Name{"f"}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"f"},
        term = model.Term{variable = model.Name{"f_g"}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    codomain = model.Type{
                      literal = model.LiteralType{
                        `boolean`}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"f_g"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"t0"},
            body = model.Term{
              typeLambda = model.TypeLambda{
                parameter = model.Name{"t1"},
                body = model.Term{
                  typeLambda = model.TypeLambda{
                    parameter = model.Name{"t2"},
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"y"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              variable = model.Name{"undefined"}}}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"t0"}, model.Name{"t1"}, model.Name{"t2"}],
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"t0"}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"t1"}},
                    codomain = model.Type{
                      variable = model.Name{"t2"}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{variable = model.Name{"f"}}}
```

#### choose pattern from mutateTrace

```
actual: print.model.let
  (hoisting.hoistPolymorphicLetBindings
    (λb:model.Binding. true)
    model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"mutateTrace"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"mutate"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"restore"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"f"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        let = model.Let{
                          bindings = [
                            model.Binding{
                              name = model.Name{"choose"},
                              term = model.Term{
                                lambda = model.Lambda{
                                  parameter = model.Name{"forLeft"},
                                  domain = none⟨model.Type⟩,
                                  body = model.Term{
                                    lambda = model.Lambda{
                                      parameter = model.Name{"forRight"},
                                      domain = none⟨model.Type⟩,
                                      body = model.Term{
                                        lambda = model.Lambda{
                                          parameter = model.Name{"e"},
                                          domain = none⟨model.Type⟩,
                                          body = model.Term{
                                            application = model.Application{
                                              function = model.Term{
                                                variable = model.Name{"forLeft"}},
                                              argument = model.Term{
                                                variable = model.Name{"e"}}}}}}}}}},
                              typeScheme = given model.TypeScheme{
                                  variables = [model.Name{"t0"}, model.Name{"t1"}, model.Name{"t2"}],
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
                                                variable = model.Name{"t1"}}}},
                                          codomain = model.Type{
                                            function = model.FunctionType{
                                              domain = model.Type{
                                                variable = model.Name{"t0"}},
                                              codomain = model.Type{
                                                variable = model.Name{"t1"}}}}}}}},
                                  constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                          body = model.Term{
                            application = model.Application{
                              function = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    application = model.Application{
                                      function = model.Term{
                                        variable = model.Name{"choose"}},
                                      argument = model.Term{
                                        variable = model.Name{"forLeft"}}}},
                                  argument = model.Term{
                                    variable = model.Name{"forRight"}}}},
                              argument = model.Term{
                                variable = model.Name{"e"}}}}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          codomain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}}}}}}}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{variable = model.Name{"mutateTrace"}}})
expected: print.model.let
  model.Let{
    bindings = [
      model.Binding{
        name = model.Name{"mutateTrace"},
        term = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"mutate"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"restore"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"f"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          application = model.Application{
                            function = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"mutateTrace_choose"}},
                                argument = model.Term{
                                  variable = model.Name{"forLeft"}}}},
                            argument = model.Term{
                              variable = model.Name{"forRight"}}}},
                        argument = model.Term{
                          variable = model.Name{"e"}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                codomain = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}},
                    codomain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}},
                        codomain = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}},
      model.Binding{
        name = model.Name{"mutateTrace_choose"},
        term = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"t0"},
            body = model.Term{
              typeLambda = model.TypeLambda{
                parameter = model.Name{"t1"},
                body = model.Term{
                  typeLambda = model.TypeLambda{
                    parameter = model.Name{"t2"},
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"forLeft"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"forRight"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"e"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      variable = model.Name{"forLeft"}},
                                    argument = model.Term{
                                      variable = model.Name{"e"}}}}}}}}}}}}}}}},
        typeScheme = given model.TypeScheme{
            variables = [model.Name{"t0"}, model.Name{"t1"}, model.Name{"t2"}],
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
                          variable = model.Name{"t1"}}}},
                    codomain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"t0"}},
                        codomain = model.Type{
                          variable = model.Name{"t1"}}}}}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
    body = model.Term{variable = model.Name{"mutateTrace"}}}
```
