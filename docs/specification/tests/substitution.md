<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.substitution

Generated from the kernel test module `hydra.core.test.substitution` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/substitution.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.classes as classes
import hydra.core.lib.lists as lists
import hydra.core.lib.literals as literals
import hydra.core.lib.maps as maps
import hydra.core.lib.sets as sets
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.substitution as substitution
import hydra.core.testing as testing
import hydra.core.typing as typing
```

## substitution

### substInType

#### empty substitution returns type unchanged

```
actual: print.model.type
  (substitution.substInType
    typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩ []⟨(model.Name, model.Type)⟩}
    model.Type{literal = model.LiteralType{`string`}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

#### substitute type variable with int32

```
actual: print.model.type
  (substitution.substInType
    typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (model.Name{"a"}, model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})⟨model.Name⟩⟨model.Type⟩]}
    model.Type{variable = model.Name{"a"}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

#### non-matching variable unchanged

```
actual: print.model.type
  (substitution.substInType
    typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (model.Name{"a"}, model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})⟨model.Name⟩⟨model.Type⟩]}
    model.Type{variable = model.Name{"b"}})
expected: print.model.type model.Type{variable = model.Name{"b"}}
```

#### substitute in function domain

```
actual: print.model.type
  (substitution.substInType
    typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (model.Name{"a"}, model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})⟨model.Name⟩⟨model.Type⟩]}
    model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"a"}},
        codomain = model.Type{literal = model.LiteralType{`string`}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

#### substitute in function codomain

```
actual: print.model.type
  (substitution.substInType
    typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
      [(model.Name{"a"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩]}
    model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        codomain = model.Type{variable = model.Name{"a"}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

#### substitute in list element type

```
actual: print.model.type
  (substitution.substInType
    typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (model.Name{"a"}, model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})⟨model.Name⟩⟨model.Type⟩]}
    model.Type{list = model.Type{variable = model.Name{"a"}}})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

#### substitute in optional type

```
actual: print.model.type
  (substitution.substInType
    typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
      [(model.Name{"a"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩]}
    model.Type{optional = model.Type{variable = model.Name{"a"}}})
expected: print.model.type model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
```

#### substitute in pair type both sides

```
actual: print.model.type
  (substitution.substInType
    typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (model.Name{"a"}, model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})⟨model.Name⟩⟨model.Type⟩]}
    model.Type{
      pair = model.PairType{
        first = model.Type{variable = model.Name{"a"}},
        second = model.Type{variable = model.Name{"a"}}}})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
      second = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

#### substitute in either type

```
actual: print.model.type
  (substitution.substInType
    typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
      [(model.Name{"a"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩]}
    model.Type{
      either = model.EitherType{
        left = model.Type{variable = model.Name{"a"}},
        right = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: print.model.type
  model.Type{
    either = model.EitherType{
      left = model.Type{literal = model.LiteralType{`string`}},
      right = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

#### substitute in map key type

```
actual: print.model.type
  (substitution.substInType
    typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
      [(model.Name{"k"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩]}
    model.Type{
      map = model.MapType{
        keys = model.Type{variable = model.Name{"k"}},
        values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
expected: print.model.type
  model.Type{
    map = model.MapType{
      keys = model.Type{literal = model.LiteralType{`string`}},
      values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
```

#### substitute in set type

```
actual: print.model.type
  (substitution.substInType
    typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (model.Name{"a"}, model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})⟨model.Name⟩⟨model.Type⟩]}
    model.Type{set = model.Type{variable = model.Name{"a"}}})
expected: print.model.type model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

#### nested substitution in list of pairs

```
actual: print.model.type
  (substitution.substInType
    typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (model.Name{"a"}, model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})⟨model.Name⟩⟨model.Type⟩]}
    model.Type{
      list = model.Type{
        pair = model.PairType{
          first = model.Type{variable = model.Name{"a"}},
          second = model.Type{literal = model.LiteralType{`string`}}}}})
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

#### multiple substitutions

```
actual: print.model.type
  (substitution.substInType
    typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (model.Name{"a"}, model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})⟨model.Name⟩⟨model.Type⟩,
        (model.Name{"b"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩]}
    model.Type{
      pair = model.PairType{
        first = model.Type{variable = model.Name{"a"}},
        second = model.Type{variable = model.Name{"b"}}}})
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
      second = model.Type{literal = model.LiteralType{`string`}}}}
```

#### forAll bound variable not substituted

```
actual: print.model.type
  (substitution.substInType
    typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (model.Name{"a"}, model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})⟨model.Name⟩⟨model.Type⟩]}
    model.Type{
      forall = model.ForallType{
        parameter = model.Name{"a"},
        body = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              variable = model.Name{"a"}},
            codomain = model.Type{
              variable = model.Name{"a"}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"a"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"a"}},
          codomain = model.Type{
            variable = model.Name{"a"}}}}}}
```

#### forAll free variable substituted

```
actual: print.model.type
  (substitution.substInType
    typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
      [(model.Name{"b"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩]}
    model.Type{
      forall = model.ForallType{
        parameter = model.Name{"a"},
        body = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              variable = model.Name{"a"}},
            codomain = model.Type{
              variable = model.Name{"b"}}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"a"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            variable = model.Name{"a"}},
          codomain = model.Type{
            literal = model.LiteralType{
              `string`}}}}}}
```

### substInTypeScheme

#### quantified variable shadows substitution

```
actual: print.model.type
  (model.TypeScheme/body
    (substitution.substInTypeScheme
      typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
        [
          (model.Name{"a"}, model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})⟨model.Name⟩⟨model.Type⟩]}
      model.TypeScheme{
        variables = [model.Name{"a"}],
        body = model.Type{
          function = model.FunctionType{
            domain = model.Type{variable = model.Name{"a"}},
            codomain = model.Type{variable = model.Name{"a"}}}},
        constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}))
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = model.Name{"a"}},
      codomain = model.Type{variable = model.Name{"a"}}}}
```

#### free variable in body is substituted

```
actual: print.model.type
  (model.TypeScheme/body
    (substitution.substInTypeScheme
      typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
        [(model.Name{"b"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩]}
      model.TypeScheme{
        variables = [model.Name{"a"}],
        body = model.Type{
          function = model.FunctionType{
            domain = model.Type{variable = model.Name{"a"}},
            codomain = model.Type{variable = model.Name{"b"}}}},
        constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}))
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = model.Name{"a"}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

#### mixed: free substituted, quantified shadowed

```
actual: print.model.type
  (model.TypeScheme/body
    (substitution.substInTypeScheme
      typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
        [
          (model.Name{"a"}, model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})⟨model.Name⟩⟨model.Type⟩,
          (model.Name{"b"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩]}
      model.TypeScheme{
        variables = [model.Name{"a"}],
        body = model.Type{
          function = model.FunctionType{
            domain = model.Type{variable = model.Name{"a"}},
            codomain = model.Type{variable = model.Name{"b"}}}},
        constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}))
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = model.Name{"a"}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

#### multiple quantifiers shadow substitution

```
actual: print.model.type
  (model.TypeScheme/body
    (substitution.substInTypeScheme
      typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
        [
          (model.Name{"a"}, model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})⟨model.Name⟩⟨model.Type⟩,
          (model.Name{"b"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩]}
      model.TypeScheme{
        variables = [model.Name{"a"}, model.Name{"b"}],
        body = model.Type{
          pair = model.PairType{
            first = model.Type{variable = model.Name{"a"}},
            second = model.Type{variable = model.Name{"b"}}}},
        constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}))
expected: print.model.type
  model.Type{
    pair = model.PairType{
      first = model.Type{variable = model.Name{"a"}},
      second = model.Type{variable = model.Name{"b"}}}}
```

#### empty quantifiers: normal substitution

```
actual: print.model.type
  (model.TypeScheme/body
    (substitution.substInTypeScheme
      typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
        [
          (model.Name{"a"}, model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})⟨model.Name⟩⟨model.Type⟩]}
      model.TypeScheme{
        variables = []⟨model.Name⟩,
        body = model.Type{variable = model.Name{"a"}},
        constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}))
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

### isComparableType

#### literal

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})
expected: "true"
```

#### unit

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{`unit`})
expected: "true"
```

#### void

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{`void`})
expected: "true"
```

#### function

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        codomain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: "false"
```

#### effect

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{effect = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}})
expected: "false"
```

#### list of maps

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{
      list = model.Type{
        map = model.MapType{
          keys = model.Type{literal = model.LiteralType{`string`}},
          values = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}})
expected: "true"
```

#### function in a pair

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{
      pair = model.PairType{
        first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
        second = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            codomain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}}}})
expected: "false"
```

#### function as a map value

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{
      map = model.MapType{
        keys = model.Type{literal = model.LiteralType{`string`}},
        values = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            codomain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}}}})
expected: "false"
```

#### effect in a list

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{list = model.Type{effect = model.Type{literal = model.LiteralType{`string`}}}})
expected: "false"
```

#### annotated function

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{
      annotated = model.AnnotatedType{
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
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              maps.empty⟨model.Name⟩⟨model.Term⟩}}})
expected: "false"
```

#### type variable

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{variable = model.Name{"t0"}})
expected: "true"
```

#### forall over a comparable body

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{
      forall = model.ForallType{
        parameter = model.Name{"a"},
        body = model.Type{list = model.Type{variable = model.Name{"a"}}}}})
expected: "true"
```

#### forall over a function

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{
      forall = model.ForallType{
        parameter = model.Name{"a"},
        body = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              variable = model.Name{"a"}},
            codomain = model.Type{
              variable = model.Name{"a"}}}}}})
expected: "false"
```

#### nominal record

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{variable = model.Name{"test.Point"}})
expected: "true"
```

#### nominal record with a function field

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{variable = model.Name{"test.WithFunction"}})
expected: "false"
```

#### nominal type nested in a set

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{set = model.Type{variable = model.Name{"test.WithFunction"}}})
expected: "false"
```

#### polymorphic wrapper at a comparable type

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{
      application = model.ApplicationType{
        function = model.Type{variable = model.Name{"test.Box"}},
        argument = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: "true"
```

#### polymorphic wrapper at a function type

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{
      application = model.ApplicationType{
        function = model.Type{variable = model.Name{"test.Box"}},
        argument = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            codomain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}}}})
expected: "false"
```

#### phantom parameter at a function type

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{
      application = model.ApplicationType{
        function = model.Type{variable = model.Name{"test.Tagged"}},
        argument = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            codomain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}}}})
expected: "true"
```

#### recursive union

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{variable = model.Name{"test.IntList"}})
expected: "true"
```

#### recursive union with a function

```
actual: literals.printBoolean
  (classes.isComparableType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"test.Point"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"x"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                model.FieldType{
                  name = model.Name{"y"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.WithFunction"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"f"},
                  type = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Box"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.Tagged"},
          model.TypeScheme{
            variables = [model.Name{"a"}],
            body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.IntList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"test.FunctionList"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                model.FieldType{
                  name = model.Name{"cons"},
                  type = model.Type{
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
                        variable = model.Name{"test.FunctionList"}}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{variable = model.Name{"test.FunctionList"}})
expected: "false"
```

### substInClassConstraints

#### ordering propagates to free variables

```
actual: strings.join
  ","
  (lists.map⟨model.Name⟩⟨string⟩
    model.Name/
    (maps.keys⟨model.Name⟩⟨model.TypeVariableConstraints⟩
      (substitution.substInClassConstraints
        (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
          [
            (
              model.Name{"test.Point"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"x"},
                      type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                    model.FieldType{
                      name = model.Name{"y"},
                      type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.WithFunction"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"f"},
                      type = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          codomain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.Box"},
              model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.Tagged"},
              model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.IntList"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                    model.FieldType{
                      name = model.Name{"cons"},
                      type = model.Type{
                        pair = model.PairType{
                          first = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.FunctionList"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                    model.FieldType{
                      name = model.Name{"cons"},
                      type = model.Type{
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
                            variable = model.Name{"test.FunctionList"}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
        typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
          [
            (
              model.Name{"t0"},
              model.Type{
                pair = model.PairType{
                  first = model.Type{variable = model.Name{"t1"}},
                  second = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}})⟨model.Name⟩⟨model.Type⟩]}
        (maps.singleton⟨model.Name⟩⟨model.TypeVariableConstraints⟩
          model.Name{"t0"}
          model.TypeVariableConstraints{
            classes = sets.singleton⟨model.TypeClassConstraint⟩
                model.TypeClassConstraint{simple = model.Name{"ordering"}}}))))
expected: "t1"
```

#### ordering is discharged by a comparable type

```
actual: strings.join
  ","
  (lists.map⟨model.Name⟩⟨string⟩
    model.Name/
    (maps.keys⟨model.Name⟩⟨model.TypeVariableConstraints⟩
      (substitution.substInClassConstraints
        (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
          [
            (
              model.Name{"test.Point"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"x"},
                      type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                    model.FieldType{
                      name = model.Name{"y"},
                      type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.WithFunction"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"f"},
                      type = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          codomain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.Box"},
              model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.Tagged"},
              model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.IntList"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                    model.FieldType{
                      name = model.Name{"cons"},
                      type = model.Type{
                        pair = model.PairType{
                          first = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.FunctionList"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                    model.FieldType{
                      name = model.Name{"cons"},
                      type = model.Type{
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
                            variable = model.Name{"test.FunctionList"}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
        typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
          [(model.Name{"t0"}, model.Type{variable = model.Name{"test.Point"}})⟨model.Name⟩⟨model.Type⟩]}
        (maps.singleton⟨model.Name⟩⟨model.TypeVariableConstraints⟩
          model.Name{"t0"}
          model.TypeVariableConstraints{
            classes = sets.singleton⟨model.TypeClassConstraint⟩
                model.TypeClassConstraint{simple = model.Name{"ordering"}}}))))
expected: ""
```

#### ordering is retained on a function type

```
actual: strings.join
  ","
  (lists.map⟨model.Name⟩⟨string⟩
    model.Name/
    (maps.keys⟨model.Name⟩⟨model.TypeVariableConstraints⟩
      (substitution.substInClassConstraints
        (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
          [
            (
              model.Name{"test.Point"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"x"},
                      type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                    model.FieldType{
                      name = model.Name{"y"},
                      type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.WithFunction"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"f"},
                      type = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          codomain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.Box"},
              model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.Tagged"},
              model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.IntList"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                    model.FieldType{
                      name = model.Name{"cons"},
                      type = model.Type{
                        pair = model.PairType{
                          first = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.FunctionList"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                    model.FieldType{
                      name = model.Name{"cons"},
                      type = model.Type{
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
                            variable = model.Name{"test.FunctionList"}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
        typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
          [
            (
              model.Name{"t0"},
              model.Type{
                function = model.FunctionType{
                  domain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  codomain = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}})⟨model.Name⟩⟨model.Type⟩]}
        (maps.singleton⟨model.Name⟩⟨model.TypeVariableConstraints⟩
          model.Name{"t0"}
          model.TypeVariableConstraints{
            classes = sets.singleton⟨model.TypeClassConstraint⟩
                model.TypeClassConstraint{simple = model.Name{"ordering"}}}))))
expected: "t0"
```

#### ordering is retained on a nominal type with a function field

```
actual: strings.join
  ","
  (lists.map⟨model.Name⟩⟨string⟩
    model.Name/
    (maps.keys⟨model.Name⟩⟨model.TypeVariableConstraints⟩
      (substitution.substInClassConstraints
        (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
          [
            (
              model.Name{"test.Point"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"x"},
                      type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                    model.FieldType{
                      name = model.Name{"y"},
                      type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.WithFunction"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"f"},
                      type = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          codomain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.Box"},
              model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.Tagged"},
              model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.IntList"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                    model.FieldType{
                      name = model.Name{"cons"},
                      type = model.Type{
                        pair = model.PairType{
                          first = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.FunctionList"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                    model.FieldType{
                      name = model.Name{"cons"},
                      type = model.Type{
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
                            variable = model.Name{"test.FunctionList"}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
        typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
          [(model.Name{"t0"}, model.Type{variable = model.Name{"test.WithFunction"}})⟨model.Name⟩⟨model.Type⟩]}
        (maps.singleton⟨model.Name⟩⟨model.TypeVariableConstraints⟩
          model.Name{"t0"}
          model.TypeVariableConstraints{
            classes = sets.singleton⟨model.TypeClassConstraint⟩
                model.TypeClassConstraint{simple = model.Name{"ordering"}}}))))
expected: "t0"
```

#### ordering is retained, not just propagated, on a function with free variables

```
actual: strings.join
  ","
  (lists.map⟨model.Name⟩⟨string⟩
    model.Name/
    (maps.keys⟨model.Name⟩⟨model.TypeVariableConstraints⟩
      (substitution.substInClassConstraints
        (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
          [
            (
              model.Name{"test.Point"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"x"},
                      type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                    model.FieldType{
                      name = model.Name{"y"},
                      type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.WithFunction"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"f"},
                      type = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          codomain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.Box"},
              model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.Tagged"},
              model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.IntList"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                    model.FieldType{
                      name = model.Name{"cons"},
                      type = model.Type{
                        pair = model.PairType{
                          first = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.FunctionList"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                    model.FieldType{
                      name = model.Name{"cons"},
                      type = model.Type{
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
                            variable = model.Name{"test.FunctionList"}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
        typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
          [
            (
              model.Name{"t0"},
              model.Type{
                pair = model.PairType{
                  first = model.Type{variable = model.Name{"t1"}},
                  second = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      codomain = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}})⟨model.Name⟩⟨model.Type⟩]}
        (maps.singleton⟨model.Name⟩⟨model.TypeVariableConstraints⟩
          model.Name{"t0"}
          model.TypeVariableConstraints{
            classes = sets.singleton⟨model.TypeClassConstraint⟩
                model.TypeClassConstraint{simple = model.Name{"ordering"}}}))))
expected: "t0,t1"
```

#### numeric propagates to a variable

```
actual: strings.join
  ","
  (lists.map⟨model.Name⟩⟨string⟩
    model.Name/
    (maps.keys⟨model.Name⟩⟨model.TypeVariableConstraints⟩
      (substitution.substInClassConstraints
        (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
          [
            (
              model.Name{"test.Point"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"x"},
                      type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
                    model.FieldType{
                      name = model.Name{"y"},
                      type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.WithFunction"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"f"},
                      type = model.Type{
                        function = model.FunctionType{
                          domain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          codomain = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.Box"},
              model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{wrap = model.Type{variable = model.Name{"a"}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.Tagged"},
              model.TypeScheme{
                variables = [model.Name{"a"}],
                body = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.IntList"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                    model.FieldType{
                      name = model.Name{"cons"},
                      type = model.Type{
                        pair = model.PairType{
                          first = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}},
                          second = model.Type{variable = model.Name{"test.IntList"}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"test.FunctionList"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"nil"}, type = model.Type{`unit`}},
                    model.FieldType{
                      name = model.Name{"cons"},
                      type = model.Type{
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
                            variable = model.Name{"test.FunctionList"}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
        typing.TypeSubst{maps.fromList⟨model.Name⟩⟨model.Type⟩
          [(model.Name{"t0"}, model.Type{variable = model.Name{"t1"}})⟨model.Name⟩⟨model.Type⟩]}
        (maps.singleton⟨model.Name⟩⟨model.TypeVariableConstraints⟩
          model.Name{"t0"}
          model.TypeVariableConstraints{
            classes = sets.singleton⟨model.TypeClassConstraint⟩
                model.TypeClassConstraint{simple = model.Name{"numeric"}}}))))
expected: "t1"
```
