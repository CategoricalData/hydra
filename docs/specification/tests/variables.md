<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.variables

Generated from the kernel test module `hydra.core.test.variables` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/variables.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.lists as lists
import hydra.core.lib.maps as maps
import hydra.core.lib.sets as sets
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.testing as testing
import hydra.core.variables as variables
```

## variables

### eagerFreeVariables

#### string literal has no eager free variables

```
actual: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩
        (λn:model.Name. model.Name/ n)
        (sets.toList⟨model.Name⟩ (variables.eagerFreeVariablesInTerm model.Term{literal = model.Literal{string = "foo"}}))),
    "}"]
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩ (λn:model.Name. model.Name/ n) (sets.toList⟨model.Name⟩ set{}⟨model.Name⟩)),
    "}"]
```

#### unapplied lambda body is deferred, not eager

```
actual: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩
        (λn:model.Name. model.Name/ n)
        (sets.toList⟨model.Name⟩
          (variables.eagerFreeVariablesInTerm
            model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"dep"}}}}))),
    "}"]
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩ (λn:model.Name. model.Name/ n) (sets.toList⟨model.Name⟩ set{}⟨model.Name⟩)),
    "}"]
```

#### ordinary application: argument lambda stays deferred, function is eager

```
actual: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩
        (λn:model.Name. model.Name/ n)
        (sets.toList⟨model.Name⟩
          (variables.eagerFreeVariablesInTerm
            model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"bind"}},
                argument = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"y"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"dep"}}}}}}))),
    "}"]
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩ (λn:model.Name. model.Name/ n) (sets.toList⟨model.Name⟩ set{model.Name{"bind"}})),
    "}"]
```

#### single-argument beta-redex: body's eager reference is visible, not deferred

```
actual: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩
        (λn:model.Name. model.Name/ n)
        (sets.toList⟨model.Name⟩
          (variables.eagerFreeVariablesInTerm
            model.Term{
              application = model.Application{
                function = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"vars"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"dep"}}}},
                argument = model.Term{list = []⟨model.Term⟩}}}))),
    "}"]
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩ (λn:model.Name. model.Name/ n) (sets.toList⟨model.Name⟩ set{model.Name{"dep"}})),
    "}"]
```

#### curried two-argument beta-redex: body's eager reference survives both layers

```
actual: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩
        (λn:model.Name. model.Name/ n)
        (sets.toList⟨model.Name⟩
          (variables.eagerFreeVariablesInTerm
            model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"vars"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"mcs"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              variable = model.Name{"dep"}}}}}},
                    argument = model.Term{
                      list = []⟨model.Term⟩}}},
                argument = model.Term{literal = model.Literal{string = "arg1"}}}}))),
    "}"]
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩ (λn:model.Name. model.Name/ n) (sets.toList⟨model.Name⟩ set{model.Name{"dep"}})),
    "}"]
```

#### curried beta-redex: bound parameters are not themselves free

```
actual: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩
        (λn:model.Name. model.Name/ n)
        (sets.toList⟨model.Name⟩
          (variables.eagerFreeVariablesInTerm
            model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"vars"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"mcs"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  variable = model.Name{"vars"}},
                                argument = model.Term{
                                  variable = model.Name{"mcs"}}}}}}}},
                    argument = model.Term{
                      list = []⟨model.Term⟩}}},
                argument = model.Term{literal = model.Literal{string = "arg1"}}}}))),
    "}"]
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩ (λn:model.Name. model.Name/ n) (sets.toList⟨model.Name⟩ set{}⟨model.Name⟩)),
    "}"]
```

#### partially-applied curried lambda: unapplied final layer stays deferred

```
actual: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩
        (λn:model.Name. model.Name/ n)
        (sets.toList⟨model.Name⟩
          (variables.eagerFreeVariablesInTerm
            model.Term{
              application = model.Application{
                function = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"vars"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"mcs"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          variable = model.Name{"dep"}}}}}},
                argument = model.Term{list = []⟨model.Term⟩}}}))),
    "}"]
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩ (λn:model.Name. model.Name/ n) (sets.toList⟨model.Name⟩ set{}⟨model.Name⟩)),
    "}"]
```

#### beta-redex argument is itself evaluated eagerly

```
actual: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩
        (λn:model.Name. model.Name/ n)
        (sets.toList⟨model.Name⟩
          (variables.eagerFreeVariablesInTerm
            model.Term{
              application = model.Application{
                function = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"vars"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"vars"}}}},
                argument = model.Term{variable = model.Name{"argDep"}}}}))),
    "}"]
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩ (λn:model.Name. model.Name/ n) (sets.toList⟨model.Name⟩ set{model.Name{"argDep"}})),
    "}"]
```

### freeVariables

#### string literal has no free variables

```
actual: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩
        (λn:model.Name. model.Name/ n)
        (sets.toList⟨model.Name⟩ (variables.freeVariablesInTerm model.Term{literal = model.Literal{string = "foo"}}))),
    "}"]
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩ (λn:model.Name. model.Name/ n) (sets.toList⟨model.Name⟩ set{}⟨model.Name⟩)),
    "}"]
```

#### single variable

```
actual: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩
        (λn:model.Name. model.Name/ n)
        (sets.toList⟨model.Name⟩ (variables.freeVariablesInTerm model.Term{variable = model.Name{"x"}}))),
    "}"]
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩ (λn:model.Name. model.Name/ n) (sets.toList⟨model.Name⟩ set{model.Name{"x"}})),
    "}"]
```

#### bound variable is not free

```
actual: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩
        (λn:model.Name. model.Name/ n)
        (sets.toList⟨model.Name⟩
          (variables.freeVariablesInTerm
            model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"y"}}}}))),
    "}"]
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩ (λn:model.Name. model.Name/ n) (sets.toList⟨model.Name⟩ set{}⟨model.Name⟩)),
    "}"]
```

#### unbound variable in lambda body

```
actual: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩
        (λn:model.Name. model.Name/ n)
        (sets.toList⟨model.Name⟩
          (variables.freeVariablesInTerm
            model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}}))),
    "}"]
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩ (λn:model.Name. model.Name/ n) (sets.toList⟨model.Name⟩ set{model.Name{"x"}})),
    "}"]
```

#### mixed free and bound variables

```
actual: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩
        (λn:model.Name. model.Name/ n)
        (sets.toList⟨model.Name⟩
          (variables.freeVariablesInTerm
            model.Term{
              list = [
                model.Term{variable = model.Name{"x"}},
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"y"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          variable = model.Name{"y"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 42:int32}}}}}]}))),
    "}"]
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩ (λn:model.Name. model.Name/ n) (sets.toList⟨model.Name⟩ set{model.Name{"x"}})),
    "}"]
```

#### multiple free variables

```
actual: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩
        (λn:model.Name. model.Name/ n)
        (sets.toList⟨model.Name⟩
          (variables.freeVariablesInTerm
            model.Term{
              list = [
                model.Term{variable = model.Name{"x"}},
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"y"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          variable = model.Name{"y"}}}},
                    argument = model.Term{variable = model.Name{"y"}}}}]}))),
    "}"]
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨model.Name⟩⟨string⟩
        (λn:model.Name. model.Name/ n)
        (sets.toList⟨model.Name⟩ set{model.Name{"x"}, model.Name{"y"}})),
    "}"]
```

### normalizeTypeVariables

#### literal without type variables unchanged

```
actual: print.model.term
  (variables.normalizeTypeVariablesInTerm
    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

#### simple let without type annotations unchanged

```
actual: print.model.term
  (variables.normalizeTypeVariablesInTerm
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"foo"},
            term = model.Term{literal = model.Literal{string = "foo"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"foo"},
          term = model.Term{literal = model.Literal{string = "foo"}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            int32 = 42:int32}}}}}
```

#### let with monomorphic type scheme unchanged

```
actual: print.model.term
  (variables.normalizeTypeVariablesInTerm
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"foo"},
            term = model.Term{literal = model.Literal{string = "foo"}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{literal = model.LiteralType{`string`}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"foo"},
          term = model.Term{literal = model.Literal{string = "foo"}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{literal = model.LiteralType{`string`}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            int32 = 42:int32}}}}}
```

#### let with monomorphic binding referencing string

```
actual: print.model.term
  (variables.normalizeTypeVariablesInTerm
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"foo"},
            term = model.Term{literal = model.Literal{string = "foo"}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{literal = model.LiteralType{`string`}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"foo"},
          term = model.Term{literal = model.Literal{string = "foo"}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{literal = model.LiteralType{`string`}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            int32 = 42:int32}}}}}
```

#### polymorphic binding with free type variable unchanged

```
actual: print.model.term
  (variables.normalizeTypeVariablesInTerm
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"foo"},
            term = model.Term{variable = model.Name{"bar"}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{variable = model.Name{"a"}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"foo"},
          term = model.Term{variable = model.Name{"bar"}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = model.Name{"a"}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            int32 = 42:int32}}}}}
```

#### monomorphic binding with typed lambda unchanged

```
actual: print.model.term
  (variables.normalizeTypeVariablesInTerm
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"foo"},
            term = model.Term{literal = model.Literal{string = "foo"}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{literal = model.LiteralType{`string`}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = given model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"a"}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
            body = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"foo"},
          term = model.Term{literal = model.Literal{string = "foo"}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{literal = model.LiteralType{`string`}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"x"},
          domain = given model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"a"}},
                codomain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
          body = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}}}
```

#### polymorphic binding with typed lambda in body unchanged

```
actual: print.model.term
  (variables.normalizeTypeVariablesInTerm
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"foo"},
            term = model.Term{variable = model.Name{"bar"}},
            typeScheme = given model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{variable = model.Name{"a"}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = given model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"a"}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
            body = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"foo"},
          term = model.Term{variable = model.Name{"bar"}},
          typeScheme = given model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = model.Name{"a"}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"x"},
          domain = given model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"a"}},
                codomain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
          body = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}}}
```

#### polymorphic identity function normalized

```
actual: print.model.term
  (variables.normalizeTypeVariablesInTerm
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
              variable = model.Name{"id"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}}}})
expected: print.model.term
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
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"t0"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    variable = model.Name{"t0"}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"id"}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}}}
```

#### polymorphic const function normalized

```
actual: print.model.term
  (variables.normalizeTypeVariablesInTerm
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
            typeScheme = given model.TypeScheme{
                variables = [model.Name{"a"}, model.Name{"b"}],
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"a"}},
                    codomain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"b"}},
                        codomain = model.Type{
                          variable = model.Name{"a"}}}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"const"}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}},
            argument = model.Term{
              literal = model.Literal{
                string = "foo"}}}}}})
expected: print.model.term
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
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"t0"}, model.Name{"t1"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        variable = model.Name{"t1"}},
                      codomain = model.Type{
                        variable = model.Name{"t0"}}}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"const"}},
              argument = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 42:int32}}}}},
          argument = model.Term{
            literal = model.Literal{
              string = "foo"}}}}}}
```

#### binding rewriting does not affect body with typed lambda

```
actual: print.model.term
  (variables.normalizeTypeVariablesInTerm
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
            parameter = model.Name{"x"},
            domain = given model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"a"}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
            body = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}}}})
expected: print.model.term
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
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"t0"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    variable = model.Name{"t0"}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"x"},
          domain = given model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"a"}},
                codomain = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
          body = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}}}
```

#### nested polymorphic lets normalized

```
actual: print.model.term
  (variables.normalizeTypeVariablesInTerm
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
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"id"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"id2"}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 42:int32}}}}}}}}}}})
expected: print.model.term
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
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"t0"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    variable = model.Name{"t0"}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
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
                  variables = [model.Name{"t0"}],
                  body = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        variable = model.Name{"t0"}},
                      codomain = model.Type{
                        variable = model.Name{"t0"}}}},
                  constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
          body = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"id"}},
              argument = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"id2"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}}}}}}
```

#### nested same substitution in bindings and environment

```
actual: print.model.term
  (variables.normalizeTypeVariablesInTerm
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
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"id2"},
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
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"id"}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}}}}}})
expected: print.model.term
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
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"t0"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    variable = model.Name{"t0"}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"id2"},
              term = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{variable = model.Name{"x"}}}},
              typeScheme = given model.TypeScheme{
                  variables = [model.Name{"t0"}],
                  body = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        variable = model.Name{"t0"}},
                      codomain = model.Type{
                        variable = model.Name{"t0"}}}},
                  constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
          body = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"id"}},
              argument = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 42:int32}}}}}}}}}
```

#### parent type variable shadows child variable

```
actual: print.model.term
  (variables.normalizeTypeVariablesInTerm
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"id"},
            term = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"id2"},
                    term = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = given model.Type{variable = model.Name{"a"}},
                        body = model.Term{variable = model.Name{"x"}}}},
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
                    parameter = model.Name{"y"},
                    domain = given model.Type{
                        variable = model.Name{"a"}},
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"id2"}},
                        argument = model.Term{
                          variable = model.Name{"y"}}}}}}}},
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
              variable = model.Name{"id"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"id"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"id2"},
                  term = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = given model.Type{variable = model.Name{"t1"}},
                      body = model.Term{variable = model.Name{"x"}}}},
                  typeScheme = given model.TypeScheme{
                      variables = [model.Name{"t1"}],
                      body = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            variable = model.Name{"t1"}},
                          codomain = model.Type{
                            variable = model.Name{"t1"}}}},
                      constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"y"},
                  domain = given model.Type{
                      variable = model.Name{"t0"}},
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"id2"}},
                      argument = model.Term{
                        variable = model.Name{"y"}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"t0"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    variable = model.Name{"t0"}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"id"}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}}}
```

#### no shadowing distinct type variables

```
actual: print.model.term
  (variables.normalizeTypeVariablesInTerm
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"id"},
            term = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"id2"},
                    term = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = given model.Type{variable = model.Name{"b"}},
                        body = model.Term{variable = model.Name{"x"}}}},
                    typeScheme = given model.TypeScheme{
                        variables = [model.Name{"b"}],
                        body = model.Type{
                          function = model.FunctionType{
                            domain = model.Type{
                              variable = model.Name{"b"}},
                            codomain = model.Type{
                              variable = model.Name{"b"}}}},
                        constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"y"},
                    domain = given model.Type{
                        variable = model.Name{"a"}},
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"id2"}},
                        argument = model.Term{
                          variable = model.Name{"y"}}}}}}}},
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
              variable = model.Name{"id"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"id"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"id2"},
                  term = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = given model.Type{variable = model.Name{"t1"}},
                      body = model.Term{variable = model.Name{"x"}}}},
                  typeScheme = given model.TypeScheme{
                      variables = [model.Name{"t1"}],
                      body = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            variable = model.Name{"t1"}},
                          codomain = model.Type{
                            variable = model.Name{"t1"}}}},
                      constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"y"},
                  domain = given model.Type{
                      variable = model.Name{"t0"}},
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"id2"}},
                      argument = model.Term{
                        variable = model.Name{"y"}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"t0"}],
              body = model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    variable = model.Name{"t0"}},
                  codomain = model.Type{
                    variable = model.Name{"t0"}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"id"}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}}}
```

#### locally free type variable in nested binding

```
actual: print.model.term
  (variables.normalizeTypeVariablesInTerm
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"fun1"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = given model.Type{variable = model.Name{"a"}},
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"y"},
                    domain = given model.Type{
                        variable = model.Name{"b"}},
                    body = model.Term{
                      let = model.Let{
                        bindings = [
                          model.Binding{
                            name = model.Name{"fun2"},
                            term = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"z"},
                                domain = given model.Type{variable = model.Name{"c"}},
                                body = model.Term{
                                  pair = (model.Term{variable = model.Name{"z"}}, model.Term{variable = model.Name{"y"}})⟨model.Term⟩⟨model.Term⟩}}},
                            typeScheme = given model.TypeScheme{
                                variables = [model.Name{"c"}],
                                body = model.Type{
                                  function = model.FunctionType{
                                    domain = model.Type{
                                      variable = model.Name{"c"}},
                                    codomain = model.Type{
                                      pair = model.PairType{
                                        first = model.Type{
                                          variable = model.Name{"c"}},
                                        second = model.Type{
                                          variable = model.Name{"b"}}}}}},
                                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"fun2"}},
                            argument = model.Term{
                              variable = model.Name{"x"}}}}}}}}}},
            typeScheme = given model.TypeScheme{
                variables = [model.Name{"a"}, model.Name{"b"}],
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"a"}},
                    codomain = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"b"}},
                        codomain = model.Type{
                          pair = model.PairType{
                            first = model.Type{
                              variable = model.Name{"a"}},
                            second = model.Type{
                              variable = model.Name{"b"}}}}}}}},
                constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"fun1"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "foo"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"fun1"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x"},
              domain = given model.Type{variable = model.Name{"t0"}},
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"y"},
                  domain = given model.Type{
                      variable = model.Name{"t1"}},
                  body = model.Term{
                    let = model.Let{
                      bindings = [
                        model.Binding{
                          name = model.Name{"fun2"},
                          term = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"z"},
                              domain = given model.Type{variable = model.Name{"t2"}},
                              body = model.Term{
                                pair = (model.Term{variable = model.Name{"z"}}, model.Term{variable = model.Name{"y"}})⟨model.Term⟩⟨model.Term⟩}}},
                          typeScheme = given model.TypeScheme{
                              variables = [model.Name{"t2"}],
                              body = model.Type{
                                function = model.FunctionType{
                                  domain = model.Type{
                                    variable = model.Name{"t2"}},
                                  codomain = model.Type{
                                    pair = model.PairType{
                                      first = model.Type{
                                        variable = model.Name{"t2"}},
                                      second = model.Type{
                                        variable = model.Name{"t1"}}}}}},
                              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"fun2"}},
                          argument = model.Term{
                            variable = model.Name{"x"}}}}}}}}}},
          typeScheme = given model.TypeScheme{
              variables = [model.Name{"t0"}, model.Name{"t1"}],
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
                            variable = model.Name{"t1"}}}}}}}},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"fun1"}},
              argument = model.Term{
                literal = model.Literal{
                  string = "foo"}}}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}}}
```

### unshadowVariables

#### literal unchanged

```
actual: print.model.term
  (variables.unshadowVariables model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

#### variable unchanged

```
actual: print.model.term (variables.unshadowVariables model.Term{variable = model.Name{"x"}})
expected: print.model.term model.Term{variable = model.Name{"x"}}
```

#### single lambda unchanged

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{variable = model.Name{"x"}}}}
```

#### distinct lambda parameters unchanged

```
actual: print.model.term
  (variables.unshadowVariables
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
            list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}}}}
```

#### let with no shadowing unchanged

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"x"}}}}
```

#### let and lambda with distinct names unchanged

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"y"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}}}}
```

#### inner lambda shadows outer lambda

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              variable = model.Name{"x"}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"x2"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            variable = model.Name{"x2"}}}}}}
```

#### inner lambda shadows outer - body references both

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          list = [
            model.Term{variable = model.Name{"x"}},
            model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}}]}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        list = [
          model.Term{variable = model.Name{"x"}},
          model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x2"},
              domain = none⟨model.Type⟩,
              body = model.Term{variable = model.Name{"x2"}}}}]}}}
```

#### triple nested lambda same name

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"x2"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x3"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                variable = model.Name{"x3"}}}}}}}}
```

#### two parameters shadow sequentially

```
actual: print.model.term
  (variables.unshadowVariables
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
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"y"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}}}}}}}})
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
              parameter = model.Name{"x2"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"y2"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    list = [model.Term{variable = model.Name{"x2"}}, model.Term{variable = model.Name{"y2"}}]}}}}}}}}}
```

#### lambda shadows let-bound variable

```
actual: print.model.term
  (variables.unshadowVariables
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
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"x2"},
          domain = none⟨model.Type⟩,
          body = model.Term{variable = model.Name{"x2"}}}}}}
```

#### lambda shadows one of multiple let bindings

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"x2"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            list = [model.Term{variable = model.Name{"x2"}}, model.Term{variable = model.Name{"y"}}]}}}}}
```

#### inner let body with lambda shadowing outer let

```
actual: print.model.term
  (variables.unshadowVariables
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
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}}}})
expected: print.model.term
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
              term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x2"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                variable = model.Name{"x2"}}}}}}}}
```

#### inner let shadows outer let - body references both

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          list = [
            model.Term{variable = model.Name{"x"}},
            model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{variable = model.Name{"x"}}}}]}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        list = [
          model.Term{variable = model.Name{"x"}},
          model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"x2"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{variable = model.Name{"x2"}}}}]}}}
```

#### inner let shadows outer let, nested inside sibling lambdas (module-doc generation shape)

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"mod"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              list = [
                model.Term{variable = model.Name{"x"}},
                model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"d"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      let = model.Let{
                        bindings = [
                          model.Binding{
                            name = model.Name{"x"},
                            term = model.Term{variable = model.Name{"d"}},
                            typeScheme = none⟨model.TypeScheme⟩}],
                        body = model.Term{variable = model.Name{"x"}}}}}}]}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"mod"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            list = [
              model.Term{variable = model.Name{"x"}},
              model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"d"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    let = model.Let{
                      bindings = [
                        model.Binding{
                          name = model.Name{"x2"},
                          term = model.Term{variable = model.Name{"d"}},
                          typeScheme = none⟨model.TypeScheme⟩}],
                      body = model.Term{variable = model.Name{"x2"}}}}}}]}}}}}
```

#### self-recursive inner let-bound name resolves to its own renamed binding

```
actual: print.model.term
  (variables.unshadowVariables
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
                term = model.Term{variable = model.Name{"x"}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{variable = model.Name{"x"}}}}}})
expected: print.model.term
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
              name = model.Name{"x2"},
              term = model.Term{variable = model.Name{"x2"}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{variable = model.Name{"x2"}}}}}}
```

#### shadowed lambda in function position of application

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"f"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"f"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"f"}}}},
            argument = model.Term{
              variable = model.Name{"f"}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"f"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        application = model.Application{
          function = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"f2"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                variable = model.Name{"f2"}}}},
          argument = model.Term{
            variable = model.Name{"f"}}}}}}
```

#### shadowed lambdas in list elements

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          list = [
            model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}},
            model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}}]}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        list = [
          model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x2"},
              domain = none⟨model.Type⟩,
              body = model.Term{variable = model.Name{"x2"}}}},
          model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x2"},
              domain = none⟨model.Type⟩,
              body = model.Term{variable = model.Name{"x2"}}}}]}}}
```

#### shadowed lambda in record field

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          record = model.Record{
            typeName = model.Name{"Pair"},
            fields = [
              model.Field{
                name = model.Name{"fst"},
                term = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{variable = model.Name{"x"}}}}},
              model.Field{name = model.Name{"snd"}, term = model.Term{variable = model.Name{"x"}}}]}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        record = model.Record{
          typeName = model.Name{"Pair"},
          fields = [
            model.Field{
              name = model.Name{"fst"},
              term = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x2"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{variable = model.Name{"x2"}}}}},
            model.Field{name = model.Name{"snd"}, term = model.Term{variable = model.Name{"x"}}}]}}}}
```

#### shadowed lambda in case branch

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          cases = model.CaseStatement{
            typeName = model.Name{"Maybe"},
            default = none⟨model.Term⟩,
            cases = [
              model.CaseAlternative{
                name = model.Name{"nothing"},
                handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}},
              model.CaseAlternative{
                name = model.Name{"just"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{variable = model.Name{"x"}}}}}]}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        cases = model.CaseStatement{
          typeName = model.Name{"Maybe"},
          default = none⟨model.Term⟩,
          cases = [
            model.CaseAlternative{
              name = model.Name{"nothing"},
              handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}},
            model.CaseAlternative{
              name = model.Name{"just"},
              handler = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x2"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{variable = model.Name{"x2"}}}}}]}}}}
```

#### shadowed lambda in pair

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          pair = (
              model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{variable = model.Name{"x"}}}},
              model.Term{variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        pair = (
            model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x2"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x2"}}}},
            model.Term{variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}}}
```

#### shadowed lambda inside optional

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          optional = given model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        optional = given model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x2"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                variable = model.Name{"x2"}}}}}}}
```

#### shadowed lambda inside set element

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          set = set{
            model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        set = set{
          model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x2"},
              domain = none⟨model.Type⟩,
              body = model.Term{variable = model.Name{"x2"}}}}}}}}
```

#### shadowed lambda in union injection

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          inject = model.Injection{
            typeName = model.Name{"Result"},
            field = model.Field{
              name = model.Name{"ok"},
              term = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        inject = model.Injection{
          typeName = model.Name{"Result"},
          field = model.Field{
            name = model.Name{"ok"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x2"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x2"}}}}}}}}}
```

#### shadowed lambda inside wrapped term

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          wrap = model.WrappedTerm{
            typeName = model.Name{"Age"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        wrap = model.WrappedTerm{
          typeName = model.Name{"Age"},
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x2"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                variable = model.Name{"x2"}}}}}}}}
```

#### shadowed lambda inside type lambda

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"a"},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        typeLambda = model.TypeLambda{
          parameter = model.Name{"a"},
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x2"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                variable = model.Name{"x2"}}}}}}}}
```

#### shadowed lambda inside type application

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          typeApplication = model.TypeApplicationTerm{
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}},
            type = model.Type{
              literal = model.LiteralType{
                `string`}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        typeApplication = model.TypeApplicationTerm{
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x2"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                variable = model.Name{"x2"}}}},
          type = model.Type{
            literal = model.LiteralType{
              `string`}}}}}}
```

#### shadowed lambda inside annotated term

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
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
                  map{}⟨model.Name⟩⟨model.Term⟩}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        annotated = model.AnnotatedTerm{
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x2"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                variable = model.Name{"x2"}}}},
          annotation = model.Term{
            map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                (λn:model.Name. model.Term{
                    variable = n})
                map{}⟨model.Name⟩⟨model.Term⟩}}}}}
```

#### shadowing at multiple depths

```
actual: print.model.term
  (variables.unshadowVariables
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
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"y"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}}}}}}}})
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
              parameter = model.Name{"x2"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"y2"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    list = [model.Term{variable = model.Name{"x2"}}, model.Term{variable = model.Name{"y2"}}]}}}}}}}}}
```

#### let then lambda then lambda all same name

```
actual: print.model.term
  (variables.unshadowVariables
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
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"x2"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"x3"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                variable = model.Name{"x3"}}}}}}}}
```

#### lambda with shadowing in let binding value

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"y"},
                term = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{variable = model.Name{"x"}}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"y"}},
                argument = model.Term{
                  variable = model.Name{"x"}}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"y"},
              term = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x2"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{variable = model.Name{"x2"}}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"y"}},
              argument = model.Term{
                variable = model.Name{"x"}}}}}}}}
```

#### application without shadowing unchanged

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"f"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"f"}},
      argument = model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            int32 = 42:int32}}}}}
```

#### list of literals unchanged

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      list = [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

#### nested record unchanged

```
actual: print.model.term
  (variables.unshadowVariables
    model.Term{
      record = model.Record{
        typeName = model.Name{"Point"},
        fields = [
          model.Field{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}},
          model.Field{
            name = model.Name{"y"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}]}})
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"Point"},
      fields = [
        model.Field{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}},
        model.Field{
          name = model.Name{"y"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}]}}
```
