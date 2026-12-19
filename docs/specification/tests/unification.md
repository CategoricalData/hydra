<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.unification

Generated from the kernel test module `hydra.core.test.unification` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/unification.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.inference as inference
import hydra.core.lexical as lexical
import hydra.core.lib.eithers as eithers
import hydra.core.lib.lists as lists
import hydra.core.lib.literals as literals
import hydra.core.lib.maps as maps
import hydra.core.lib.pairs as pairs
import hydra.core.lib.sets as sets
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.testing as testing
import hydra.core.typing as typing
import hydra.core.unification as unification
```

## unification

### variableOccursInType

#### variable occurs in itself

```
actual: literals.printBoolean (unification.variableOccursInType model.Name{"a"} model.Type{variable = model.Name{"a"}})
expected: literals.printBoolean true
```

#### variable does not occur in different variable

```
actual: literals.printBoolean (unification.variableOccursInType model.Name{"a"} model.Type{variable = model.Name{"b"}})
expected: literals.printBoolean false
```

#### variable does not occur in int32

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})
expected: literals.printBoolean false
```

#### variable does not occur in string

```
actual: literals.printBoolean
  (unification.variableOccursInType model.Name{"a"} model.Type{literal = model.LiteralType{`string`}})
expected: literals.printBoolean false
```

#### variable occurs in list element type

```
actual: literals.printBoolean
  (unification.variableOccursInType model.Name{"a"} model.Type{list = model.Type{variable = model.Name{"a"}}})
expected: literals.printBoolean true
```

#### variable does not occur in list of different type

```
actual: literals.printBoolean
  (unification.variableOccursInType model.Name{"a"} model.Type{list = model.Type{variable = model.Name{"b"}}})
expected: literals.printBoolean false
```

#### variable occurs in function domain

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"a"}},
        codomain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: literals.printBoolean true
```

#### variable occurs in function codomain

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        codomain = model.Type{variable = model.Name{"a"}}}})
expected: literals.printBoolean true
```

#### variable does not occur in function with different vars

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"b"}},
        codomain = model.Type{variable = model.Name{"c"}}}})
expected: literals.printBoolean false
```

#### variable occurs in optional type

```
actual: literals.printBoolean
  (unification.variableOccursInType model.Name{"a"} model.Type{optional = model.Type{variable = model.Name{"a"}}})
expected: literals.printBoolean true
```

#### variable occurs in pair first

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{
      pair = model.PairType{
        first = model.Type{variable = model.Name{"a"}},
        second = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: literals.printBoolean true
```

#### variable occurs in pair second

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{
      pair = model.PairType{
        first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
        second = model.Type{variable = model.Name{"a"}}}})
expected: literals.printBoolean true
```

#### variable occurs in either left

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{
      either = model.EitherType{
        left = model.Type{variable = model.Name{"a"}},
        right = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: literals.printBoolean true
```

#### variable occurs in either right

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{
      either = model.EitherType{
        left = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        right = model.Type{variable = model.Name{"a"}}}})
expected: literals.printBoolean true
```

#### variable occurs in map key type

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{
      map = model.MapType{
        keys = model.Type{variable = model.Name{"a"}},
        values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
expected: literals.printBoolean true
```

#### variable occurs in map value type

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{
      map = model.MapType{
        keys = model.Type{literal = model.LiteralType{`string`}},
        values = model.Type{variable = model.Name{"a"}}}})
expected: literals.printBoolean true
```

#### variable occurs in set type

```
actual: literals.printBoolean
  (unification.variableOccursInType model.Name{"a"} model.Type{set = model.Type{variable = model.Name{"a"}}})
expected: literals.printBoolean true
```

#### variable occurs in nested list

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{list = model.Type{list = model.Type{variable = model.Name{"a"}}}})
expected: literals.printBoolean true
```

#### variable occurs in list of functions

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{
      list = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}},
          codomain = model.Type{variable = model.Name{"a"}}}}})
expected: literals.printBoolean true
```

#### variable does not occur in complex type without it

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{
      function = model.FunctionType{
        domain = model.Type{
          list = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}},
        codomain = model.Type{
          optional = model.Type{
            pair = model.PairType{
              first = model.Type{
                literal = model.LiteralType{
                  `string`}},
              second = model.Type{
                variable = model.Name{"b"}}}}}}})
expected: literals.printBoolean false
```

#### variable occurs deep in complex type

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{
      function = model.FunctionType{
        domain = model.Type{
          list = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}},
        codomain = model.Type{
          optional = model.Type{
            pair = model.PairType{
              first = model.Type{
                literal = model.LiteralType{
                  `string`}},
              second = model.Type{
                variable = model.Name{"a"}}}}}}})
expected: literals.printBoolean true
```

#### variable occurs in forAll body

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{
      forall = model.ForallType{
        parameter = model.Name{"b"},
        body = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              variable = model.Name{"b"}},
            codomain = model.Type{
              variable = model.Name{"a"}}}}}})
expected: literals.printBoolean true
```

#### variable occurs in forAll bound position

```
actual: literals.printBoolean
  (unification.variableOccursInType
    model.Name{"a"}
    model.Type{
      forall = model.ForallType{
        parameter = model.Name{"a"},
        body = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              variable = model.Name{"a"}},
            codomain = model.Type{
              variable = model.Name{"a"}}}}}})
expected: literals.printBoolean true
```

### unifyTypes

#### unify identical int32 types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
    model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ typing.TypeSubst{map{}⟨model.Name⟩⟨model.Type⟩}))),
    "}"]
```

#### unify identical string types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{literal = model.LiteralType{`string`}}
    model.Type{literal = model.LiteralType{`string`}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ typing.TypeSubst{map{}⟨model.Name⟩⟨model.Type⟩}))),
    "}"]
```

#### unify identical variable types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{variable = model.Name{"a"}}
    model.Type{variable = model.Name{"a"}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ typing.TypeSubst{map{}⟨model.Name⟩⟨model.Type⟩}))),
    "}"]
```

#### unify variable with int32

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{variable = model.Name{"a"}}
    model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩
          (typing.TypeSubst/
            typing.TypeSubst{map{model.Name{"a"} = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}))),
    "}"]
```

#### unify int32 with variable

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
    model.Type{variable = model.Name{"a"}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩
          (typing.TypeSubst/
            typing.TypeSubst{map{model.Name{"a"} = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}))),
    "}"]
```

#### unify two different variables

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{variable = model.Name{"a"}}
    model.Type{variable = model.Name{"b"}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩
          (typing.TypeSubst/ typing.TypeSubst{map{model.Name{"a"} = model.Type{variable = model.Name{"b"}}}}))),
    "}"]
```

#### unify list of variables with list of int32

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{list = model.Type{variable = model.Name{"a"}}}
    model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩
          (typing.TypeSubst/
            typing.TypeSubst{map{model.Name{"a"} = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}))),
    "}"]
```

#### unify identical list types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
    model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ typing.TypeSubst{map{}⟨model.Name⟩⟨model.Type⟩}))),
    "}"]
```

#### unify function types with variables

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"a"}},
        codomain = model.Type{variable = model.Name{"b"}}}}
    model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        codomain = model.Type{literal = model.LiteralType{`string`}}}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩
          (typing.TypeSubst/
            typing.TypeSubst{map{
              model.Name{"a"} = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
              model.Name{"b"} = model.Type{literal = model.LiteralType{`string`}}}}))),
    "}"]
```

#### unify identical function types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        codomain = model.Type{literal = model.LiteralType{`string`}}}}
    model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        codomain = model.Type{literal = model.LiteralType{`string`}}}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ typing.TypeSubst{map{}⟨model.Name⟩⟨model.Type⟩}))),
    "}"]
```

#### unify optional types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{optional = model.Type{variable = model.Name{"a"}}}
    model.Type{optional = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩
          (typing.TypeSubst/
            typing.TypeSubst{map{model.Name{"a"} = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}))),
    "}"]
```

#### unify pair types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{
      pair = model.PairType{
        first = model.Type{variable = model.Name{"a"}},
        second = model.Type{variable = model.Name{"b"}}}}
    model.Type{
      pair = model.PairType{
        first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
        second = model.Type{literal = model.LiteralType{`string`}}}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩
          (typing.TypeSubst/
            typing.TypeSubst{map{
              model.Name{"a"} = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
              model.Name{"b"} = model.Type{literal = model.LiteralType{`string`}}}}))),
    "}"]
```

#### unify either types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{
      either = model.EitherType{
        left = model.Type{variable = model.Name{"a"}},
        right = model.Type{variable = model.Name{"b"}}}}
    model.Type{
      either = model.EitherType{
        left = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        right = model.Type{literal = model.LiteralType{`string`}}}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩
          (typing.TypeSubst/
            typing.TypeSubst{map{
              model.Name{"a"} = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
              model.Name{"b"} = model.Type{literal = model.LiteralType{`string`}}}}))),
    "}"]
```

#### unify map types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{
      map = model.MapType{
        keys = model.Type{variable = model.Name{"k"}},
        values = model.Type{variable = model.Name{"v"}}}}
    model.Type{
      map = model.MapType{
        keys = model.Type{literal = model.LiteralType{`string`}},
        values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩
          (typing.TypeSubst/
            typing.TypeSubst{map{
              model.Name{"k"} = model.Type{literal = model.LiteralType{`string`}},
              model.Name{"v"} = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}))),
    "}"]
```

#### unify set types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{set = model.Type{variable = model.Name{"a"}}}
    model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩
          (typing.TypeSubst/
            typing.TypeSubst{map{model.Name{"a"} = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}))),
    "}"]
```

#### unify unit types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{`unit`}
    model.Type{`unit`}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ typing.TypeSubst{map{}⟨model.Name⟩⟨model.Type⟩}))),
    "}"]
```

#### fail to unify int32 with string

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
    model.Type{literal = model.LiteralType{`string`}}
    "test")
expected: "failure"
```

#### fail to unify list with function

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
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
    "test")
expected: "failure"
```

#### occur check: variable with list containing it

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    model.Type{variable = model.Name{"a"}}
    model.Type{list = model.Type{variable = model.Name{"a"}}}
    "test")
expected: "failure"
```

#### unify a schema name with itself

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        [model.Name{"Foo"}]))
    model.Type{variable = model.Name{"Foo"}}
    model.Type{variable = model.Name{"Foo"}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ typing.TypeSubst{map{}⟨model.Name⟩⟨model.Type⟩}))),
    "}"]
```

#### unify a schema name (left) with a free variable

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        [model.Name{"Foo"}]))
    model.Type{variable = model.Name{"Foo"}}
    model.Type{variable = model.Name{"a"}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩
          (typing.TypeSubst/ typing.TypeSubst{map{model.Name{"a"} = model.Type{variable = model.Name{"Foo"}}}}))),
    "}"]
```

#### unify a free variable with a schema name (right)

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        [model.Name{"Foo"}]))
    model.Type{variable = model.Name{"a"}}
    model.Type{variable = model.Name{"Foo"}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩
          (typing.TypeSubst/ typing.TypeSubst{map{model.Name{"a"} = model.Type{variable = model.Name{"Foo"}}}}))),
    "}"]
```

#### fail to unify a schema name (left) with an unrelated concrete type

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{record = []⟨model.FieldType⟩},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        [model.Name{"Foo"}]))
    model.Type{variable = model.Name{"Foo"}}
    model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
    "test")
expected: "failure"
```

#### fail to unify an unrelated concrete type with a schema name (right)

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{record = []⟨model.FieldType⟩},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        [model.Name{"Foo"}]))
    model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
    model.Type{variable = model.Name{"Foo"}}
    "test")
expected: "failure"
```

#### unify a transparent schema name with a matching concrete type

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"Foo"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
            constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{variable = model.Name{"Foo"}}
    model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ typing.TypeSubst{map{}⟨model.Name⟩⟨model.Type⟩}))),
    "}"]
```

#### unify a schema name nested in a list with itself

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        [model.Name{"Foo"}]))
    model.Type{list = model.Type{variable = model.Name{"Foo"}}}
    model.Type{list = model.Type{variable = model.Name{"Foo"}}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ typing.TypeSubst{map{}⟨model.Name⟩⟨model.Type⟩}))),
    "}"]
```

#### fail to unify two distinct schema names

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        [model.Name{"Foo"}, model.Name{"Bar"}]))
    model.Type{variable = model.Name{"Foo"}}
    model.Type{variable = model.Name{"Bar"}}
    "test")
expected: "failure"
```

### unifyTypeConstraintsRigid

#### rigid variable does not bind to a concrete type

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypeConstraintsRigid⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    (sets.fromList⟨model.Name⟩ [model.Name{"t"}])
    [
      typing.TypeConstraint{
        left = model.Type{variable = model.Name{"t"}},
        right = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
        comment = "test"}])
expected: "failure"
```

#### rigid variable does not bind to a concrete type (flipped)

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypeConstraintsRigid⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    (sets.fromList⟨model.Name⟩ [model.Name{"t"}])
    [
      typing.TypeConstraint{
        left = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
        right = model.Type{variable = model.Name{"t"}},
        comment = "test"}])
expected: "failure"
```

#### rigid variable unifies with itself

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypeConstraintsRigid⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    (sets.fromList⟨model.Name⟩ [model.Name{"t"}])
    [
      typing.TypeConstraint{
        left = model.Type{variable = model.Name{"t"}},
        right = model.Type{variable = model.Name{"t"}},
        comment = "test"}])
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ typing.TypeSubst{map{}⟨model.Name⟩⟨model.Type⟩}))),
    "}"]
```

#### two distinct rigid variables do not unify

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypeConstraintsRigid⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    (sets.fromList⟨model.Name⟩ [model.Name{"s"}, model.Name{"t"}])
    [
      typing.TypeConstraint{
        left = model.Type{variable = model.Name{"s"}},
        right = model.Type{variable = model.Name{"t"}},
        comment = "test"}])
expected: "failure"
```

#### flexible variable binds to rigid variable (rigid on the right)

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypeConstraintsRigid⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    (sets.fromList⟨model.Name⟩ [model.Name{"t"}])
    [
      typing.TypeConstraint{
        left = model.Type{variable = model.Name{"a"}},
        right = model.Type{variable = model.Name{"t"}},
        comment = "test"}])
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩
          (typing.TypeSubst/ typing.TypeSubst{map{model.Name{"a"} = model.Type{variable = model.Name{"t"}}}}))),
    "}"]
```

#### flexible variable binds to rigid variable (rigid on the left)

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypeConstraintsRigid⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        []⟨model.Name⟩))
    (sets.fromList⟨model.Name⟩ [model.Name{"t"}])
    [
      typing.TypeConstraint{
        left = model.Type{variable = model.Name{"t"}},
        right = model.Type{variable = model.Name{"a"}},
        comment = "test"}])
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
        (λp:(model.Name, model.Type). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Type⟩
          (typing.TypeSubst/ typing.TypeSubst{map{model.Name{"a"} = model.Type{variable = model.Name{"t"}}}}))),
    "}"]
```

#### rigid variable does not bind to a schema name (rigid on the left)

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypeConstraintsRigid⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        [model.Name{"Person"}]))
    (sets.fromList⟨model.Name⟩ [model.Name{"t"}])
    [
      typing.TypeConstraint{
        left = model.Type{variable = model.Name{"t"}},
        right = model.Type{variable = model.Name{"Person"}},
        comment = "test"}])
expected: "failure"
```

#### rigid variable does not bind to a schema name (rigid on the right)

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨typing.TypeSubst⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λts:typing.TypeSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Type)⟩⟨string⟩
            (λp:(model.Name, model.Type). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Type⟩ p), ": ", print.model.type (pairs.second⟨model.Name⟩⟨model.Type⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Type⟩ (typing.TypeSubst/ ts))),
        "}"])
  (unification.unifyTypeConstraintsRigid⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      (lists.map⟨model.Name⟩⟨(model.Name, model.TypeScheme)⟩
        (λn:model.Name. (
            n,
            model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{variable = n},
              constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩)
        [model.Name{"Person"}]))
    (sets.fromList⟨model.Name⟩ [model.Name{"t"}])
    [
      typing.TypeConstraint{
        left = model.Type{variable = model.Name{"Person"}},
        right = model.Type{variable = model.Name{"t"}},
        comment = "test"}])
expected: "failure"
```

### expandTransparentAliasesInType

#### expand a bare alias

```
actual: print.model.type
  (inference.expandTransparentAliasesInType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"Seq"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              list = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}},
            constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{variable = model.Name{"Seq"}})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

#### expand an alias nested in a list

```
actual: print.model.type
  (inference.expandTransparentAliasesInType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"Seq"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              list = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}},
            constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{list = model.Type{variable = model.Name{"Seq"}}})
expected: print.model.type
  model.Type{list = model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
```

#### expand an alias of an alias

```
actual: print.model.type
  (inference.expandTransparentAliasesInType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"Seq"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              list = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}},
            constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"Seqs"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{list = model.Type{variable = model.Name{"Seq"}}},
            constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{variable = model.Name{"Seqs"}})
expected: print.model.type
  model.Type{list = model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
```

#### expand an alias of a primitive type

```
actual: print.model.type
  (inference.expandTransparentAliasesInType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"Degrees"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
            constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"Degrees"}},
        codomain = model.Type{variable = model.Name{"Degrees"}}}})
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

#### keep a record type name

```
actual: print.model.type
  (inference.expandTransparentAliasesInType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"Person"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [model.FieldType{name = model.Name{"firstName"}, type = model.Type{literal = model.LiteralType{`string`}}}]},
            constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{variable = model.Name{"Person"}})
expected: print.model.type model.Type{variable = model.Name{"Person"}}
```

#### keep a union type name

```
actual: print.model.type
  (inference.expandTransparentAliasesInType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"Shape"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              union = [
                model.FieldType{
                  name = model.Name{"circle"},
                  type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]},
            constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{list = model.Type{variable = model.Name{"Shape"}}})
expected: print.model.type model.Type{list = model.Type{variable = model.Name{"Shape"}}}
```

#### keep a wrapper type name

```
actual: print.model.type
  (inference.expandTransparentAliasesInType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"Degrees"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              wrap = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}},
            constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"Degrees"}},
        codomain = model.Type{variable = model.Name{"Degrees"}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{variable = model.Name{"Degrees"}},
      codomain = model.Type{variable = model.Name{"Degrees"}}}}
```

#### expand an alias of a list of records, keeping the record name

```
actual: print.model.type
  (inference.expandTransparentAliasesInType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"People"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{list = model.Type{variable = model.Name{"Person"}}},
            constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
        (
          model.Name{"Person"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [model.FieldType{name = model.Name{"firstName"}, type = model.Type{literal = model.LiteralType{`string`}}}]},
            constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{variable = model.Name{"People"}})
expected: print.model.type model.Type{list = model.Type{variable = model.Name{"Person"}}}
```

#### keep a type variable

```
actual: print.model.type
  (inference.expandTransparentAliasesInType
    (maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
      [
        (
          model.Name{"Seq"},
          model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              list = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}},
            constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩])
    model.Type{list = model.Type{variable = model.Name{"a"}}})
expected: print.model.type model.Type{list = model.Type{variable = model.Name{"a"}}}
```

### joinTypes

#### join identical int32

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨list typing.TypeConstraint⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λcs:list typing.TypeConstraint. strings.concat
      [
        "[",
        strings.join
          ", "
          (lists.map⟨typing.TypeConstraint⟩⟨string⟩
            (λc:typing.TypeConstraint. strings.concat
                ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
            cs),
        "]"])
  (unification.joinTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
    model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
    "test")
expected: strings.concat
  [
    "[",
    strings.join
      ", "
      (lists.map⟨typing.TypeConstraint⟩⟨string⟩
        (λc:typing.TypeConstraint. strings.concat
            ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
        []⟨typing.TypeConstraint⟩),
    "]"]
```

#### join identical string

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨list typing.TypeConstraint⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λcs:list typing.TypeConstraint. strings.concat
      [
        "[",
        strings.join
          ", "
          (lists.map⟨typing.TypeConstraint⟩⟨string⟩
            (λc:typing.TypeConstraint. strings.concat
                ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
            cs),
        "]"])
  (unification.joinTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    model.Type{literal = model.LiteralType{`string`}}
    model.Type{literal = model.LiteralType{`string`}}
    "test")
expected: strings.concat
  [
    "[",
    strings.join
      ", "
      (lists.map⟨typing.TypeConstraint⟩⟨string⟩
        (λc:typing.TypeConstraint. strings.concat
            ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
        []⟨typing.TypeConstraint⟩),
    "]"]
```

#### join list types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨list typing.TypeConstraint⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λcs:list typing.TypeConstraint. strings.concat
      [
        "[",
        strings.join
          ", "
          (lists.map⟨typing.TypeConstraint⟩⟨string⟩
            (λc:typing.TypeConstraint. strings.concat
                ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
            cs),
        "]"])
  (unification.joinTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    model.Type{list = model.Type{variable = model.Name{"a"}}}
    model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
    "test")
expected: strings.concat
  [
    "[",
    strings.join
      ", "
      (lists.map⟨typing.TypeConstraint⟩⟨string⟩
        (λc:typing.TypeConstraint. strings.concat
            ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
        [
          typing.TypeConstraint{
            left = model.Type{variable = model.Name{"a"}},
            right = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
            comment = "join types; test"}]),
    "]"]
```

#### join function types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨list typing.TypeConstraint⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λcs:list typing.TypeConstraint. strings.concat
      [
        "[",
        strings.join
          ", "
          (lists.map⟨typing.TypeConstraint⟩⟨string⟩
            (λc:typing.TypeConstraint. strings.concat
                ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
            cs),
        "]"])
  (unification.joinTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    model.Type{
      function = model.FunctionType{
        domain = model.Type{variable = model.Name{"a"}},
        codomain = model.Type{variable = model.Name{"b"}}}}
    model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        codomain = model.Type{literal = model.LiteralType{`string`}}}}
    "test")
expected: strings.concat
  [
    "[",
    strings.join
      ", "
      (lists.map⟨typing.TypeConstraint⟩⟨string⟩
        (λc:typing.TypeConstraint. strings.concat
            ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
        [
          typing.TypeConstraint{
            left = model.Type{variable = model.Name{"a"}},
            right = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
            comment = "join types; test"},
          typing.TypeConstraint{
            left = model.Type{variable = model.Name{"b"}},
            right = model.Type{literal = model.LiteralType{`string`}},
            comment = "join types; test"}]),
    "]"]
```

#### join optional types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨list typing.TypeConstraint⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λcs:list typing.TypeConstraint. strings.concat
      [
        "[",
        strings.join
          ", "
          (lists.map⟨typing.TypeConstraint⟩⟨string⟩
            (λc:typing.TypeConstraint. strings.concat
                ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
            cs),
        "]"])
  (unification.joinTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    model.Type{optional = model.Type{variable = model.Name{"a"}}}
    model.Type{optional = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
    "test")
expected: strings.concat
  [
    "[",
    strings.join
      ", "
      (lists.map⟨typing.TypeConstraint⟩⟨string⟩
        (λc:typing.TypeConstraint. strings.concat
            ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
        [
          typing.TypeConstraint{
            left = model.Type{variable = model.Name{"a"}},
            right = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
            comment = "join types; test"}]),
    "]"]
```

#### join pair types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨list typing.TypeConstraint⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λcs:list typing.TypeConstraint. strings.concat
      [
        "[",
        strings.join
          ", "
          (lists.map⟨typing.TypeConstraint⟩⟨string⟩
            (λc:typing.TypeConstraint. strings.concat
                ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
            cs),
        "]"])
  (unification.joinTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    model.Type{
      pair = model.PairType{
        first = model.Type{variable = model.Name{"a"}},
        second = model.Type{variable = model.Name{"b"}}}}
    model.Type{
      pair = model.PairType{
        first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
        second = model.Type{literal = model.LiteralType{`string`}}}}
    "test")
expected: strings.concat
  [
    "[",
    strings.join
      ", "
      (lists.map⟨typing.TypeConstraint⟩⟨string⟩
        (λc:typing.TypeConstraint. strings.concat
            ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
        [
          typing.TypeConstraint{
            left = model.Type{variable = model.Name{"a"}},
            right = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
            comment = "join types; test"},
          typing.TypeConstraint{
            left = model.Type{variable = model.Name{"b"}},
            right = model.Type{literal = model.LiteralType{`string`}},
            comment = "join types; test"}]),
    "]"]
```

#### join either types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨list typing.TypeConstraint⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λcs:list typing.TypeConstraint. strings.concat
      [
        "[",
        strings.join
          ", "
          (lists.map⟨typing.TypeConstraint⟩⟨string⟩
            (λc:typing.TypeConstraint. strings.concat
                ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
            cs),
        "]"])
  (unification.joinTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    model.Type{
      either = model.EitherType{
        left = model.Type{variable = model.Name{"a"}},
        right = model.Type{variable = model.Name{"b"}}}}
    model.Type{
      either = model.EitherType{
        left = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        right = model.Type{literal = model.LiteralType{`string`}}}}
    "test")
expected: strings.concat
  [
    "[",
    strings.join
      ", "
      (lists.map⟨typing.TypeConstraint⟩⟨string⟩
        (λc:typing.TypeConstraint. strings.concat
            ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
        [
          typing.TypeConstraint{
            left = model.Type{variable = model.Name{"a"}},
            right = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
            comment = "join types; test"},
          typing.TypeConstraint{
            left = model.Type{variable = model.Name{"b"}},
            right = model.Type{literal = model.LiteralType{`string`}},
            comment = "join types; test"}]),
    "]"]
```

#### join map types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨list typing.TypeConstraint⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λcs:list typing.TypeConstraint. strings.concat
      [
        "[",
        strings.join
          ", "
          (lists.map⟨typing.TypeConstraint⟩⟨string⟩
            (λc:typing.TypeConstraint. strings.concat
                ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
            cs),
        "]"])
  (unification.joinTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    model.Type{
      map = model.MapType{
        keys = model.Type{variable = model.Name{"k"}},
        values = model.Type{variable = model.Name{"v"}}}}
    model.Type{
      map = model.MapType{
        keys = model.Type{literal = model.LiteralType{`string`}},
        values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
    "test")
expected: strings.concat
  [
    "[",
    strings.join
      ", "
      (lists.map⟨typing.TypeConstraint⟩⟨string⟩
        (λc:typing.TypeConstraint. strings.concat
            ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
        [
          typing.TypeConstraint{
            left = model.Type{variable = model.Name{"k"}},
            right = model.Type{literal = model.LiteralType{`string`}},
            comment = "join types; test"},
          typing.TypeConstraint{
            left = model.Type{variable = model.Name{"v"}},
            right = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
            comment = "join types; test"}]),
    "]"]
```

#### join set types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨list typing.TypeConstraint⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λcs:list typing.TypeConstraint. strings.concat
      [
        "[",
        strings.join
          ", "
          (lists.map⟨typing.TypeConstraint⟩⟨string⟩
            (λc:typing.TypeConstraint. strings.concat
                ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
            cs),
        "]"])
  (unification.joinTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    model.Type{set = model.Type{variable = model.Name{"a"}}}
    model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
    "test")
expected: strings.concat
  [
    "[",
    strings.join
      ", "
      (lists.map⟨typing.TypeConstraint⟩⟨string⟩
        (λc:typing.TypeConstraint. strings.concat
            ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
        [
          typing.TypeConstraint{
            left = model.Type{variable = model.Name{"a"}},
            right = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
            comment = "join types; test"}]),
    "]"]
```

#### join unit types

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨list typing.TypeConstraint⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λcs:list typing.TypeConstraint. strings.concat
      [
        "[",
        strings.join
          ", "
          (lists.map⟨typing.TypeConstraint⟩⟨string⟩
            (λc:typing.TypeConstraint. strings.concat
                ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
            cs),
        "]"])
  (unification.joinTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    model.Type{`unit`}
    model.Type{`unit`}
    "test")
expected: strings.concat
  [
    "[",
    strings.join
      ", "
      (lists.map⟨typing.TypeConstraint⟩⟨string⟩
        (λc:typing.TypeConstraint. strings.concat
            ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
        []⟨typing.TypeConstraint⟩),
    "]"]
```

#### fail to join int32 with string

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨list typing.TypeConstraint⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λcs:list typing.TypeConstraint. strings.concat
      [
        "[",
        strings.join
          ", "
          (lists.map⟨typing.TypeConstraint⟩⟨string⟩
            (λc:typing.TypeConstraint. strings.concat
                ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
            cs),
        "]"])
  (unification.joinTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
    model.Type{literal = model.LiteralType{`string`}}
    "test")
expected: "failure"
```

#### fail to join list with function

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨list typing.TypeConstraint⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λcs:list typing.TypeConstraint. strings.concat
      [
        "[",
        strings.join
          ", "
          (lists.map⟨typing.TypeConstraint⟩⟨string⟩
            (λc:typing.TypeConstraint. strings.concat
                ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
            cs),
        "]"])
  (unification.joinTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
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
    "test")
expected: "failure"
```

#### fail to join pair with either

```
actual: eithers.either⟨hydra.core.errors.UnificationError⟩⟨list typing.TypeConstraint⟩⟨string⟩
  (λ_:hydra.core.errors.UnificationError. "failure")
  (λcs:list typing.TypeConstraint. strings.concat
      [
        "[",
        strings.join
          ", "
          (lists.map⟨typing.TypeConstraint⟩⟨string⟩
            (λc:typing.TypeConstraint. strings.concat
                ["(", print.model.type (typing.TypeConstraint/left c), " ~ ", print.model.type (typing.TypeConstraint/right c), ")"])
            cs),
        "]"])
  (unification.joinTypes⟨typing.InferenceContext⟩
    lexical.emptyInferenceContext
    model.Type{
      pair = model.PairType{
        first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
        second = model.Type{literal = model.LiteralType{`string`}}}}
    model.Type{
      either = model.EitherType{
        left = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        right = model.Type{literal = model.LiteralType{`string`}}}}
    "test")
expected: "failure"
```

### unifyTerms

#### unify identical literals

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ []⟨model.Name⟩)
    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}
    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
        (λp:(model.Name, model.Term). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ typing.TermSubst{map{}⟨model.Name⟩⟨model.Term⟩}))),
    "}"]
```

#### unify identical references

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ []⟨model.Name⟩)
    model.Term{variable = model.Name{"r"}}
    model.Term{variable = model.Name{"r"}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
        (λp:(model.Name, model.Term). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ typing.TermSubst{map{}⟨model.Name⟩⟨model.Term⟩}))),
    "}"]
```

#### unify null with literal

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ [model.Name{"x"}])
    model.Term{variable = model.Name{"x"}}
    model.Term{literal = model.Literal{string = "a"}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
        (λp:(model.Name, model.Term). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Term⟩
          (typing.TermSubst/ typing.TermSubst{map{model.Name{"x"} = model.Term{literal = model.Literal{string = "a"}}}}))),
    "}"]
```

#### unify literal with null

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ [model.Name{"x"}])
    model.Term{literal = model.Literal{string = "a"}}
    model.Term{variable = model.Name{"x"}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
        (λp:(model.Name, model.Term). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Term⟩
          (typing.TermSubst/ typing.TermSubst{map{model.Name{"x"} = model.Term{literal = model.Literal{string = "a"}}}}))),
    "}"]
```

#### unify two nulls

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ [model.Name{"x"}, model.Name{"y"}])
    model.Term{variable = model.Name{"x"}}
    model.Term{variable = model.Name{"y"}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
        (λp:(model.Name, model.Term). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Term⟩
          (typing.TermSubst/ typing.TermSubst{map{model.Name{"x"} = model.Term{variable = model.Name{"y"}}}}))),
    "}"]
```

#### unify lists elementwise

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ [model.Name{"x"}, model.Name{"y"}])
    model.Term{list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}
    model.Term{
      list = [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
        (λp:(model.Name, model.Term). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Term⟩
          (typing.TermSubst/
            typing.TermSubst{map{
              model.Name{"x"} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
              model.Name{"y"} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}}))),
    "}"]
```

#### unify pairs

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ [model.Name{"x"}])
    model.Term{
      pair = (
          model.Term{variable = model.Name{"x"}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩}
    model.Term{
      pair = (
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
        (λp:(model.Name, model.Term). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Term⟩
          (typing.TermSubst/
            typing.TermSubst{map{
              model.Name{"x"} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}}))),
    "}"]
```

#### unify records fieldwise

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ [model.Name{"x"}])
    model.Term{
      record = model.Record{
        typeName = model.Name{"Person"},
        fields = [model.Field{name = model.Name{"name"}, term = model.Term{variable = model.Name{"x"}}}]}}
    model.Term{
      record = model.Record{
        typeName = model.Name{"Person"},
        fields = [model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Ford"}}}]}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
        (λp:(model.Name, model.Term). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Term⟩
          (typing.TermSubst/ typing.TermSubst{map{model.Name{"x"} = model.Term{literal = model.Literal{string = "Ford"}}}}))),
    "}"]
```

#### unify optionals

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ [model.Name{"x"}])
    model.Term{optional = given model.Term{variable = model.Name{"x"}}}
    model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
        (λp:(model.Name, model.Term). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Term⟩
          (typing.TermSubst/
            typing.TermSubst{map{
              model.Name{"x"} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}}))),
    "}"]
```

#### unify shared null consistently

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ [model.Name{"x"}])
    model.Term{
      pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}
    model.Term{
      pair = (
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩}
    "test")
expected: strings.concat
  [
    "{",
    strings.join
      ", "
      (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
        (λp:(model.Name, model.Term). strings.concat
            [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
        (maps.toList⟨model.Name⟩⟨model.Term⟩
          (typing.TermSubst/
            typing.TermSubst{map{
              model.Name{"x"} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}}))),
    "}"]
```

#### unify shared null with conflicting literals

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ [model.Name{"x"}])
    model.Term{
      pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}
    model.Term{
      pair = (
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩}
    "test")
expected: "failure"
```

#### unify reference with literal

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ []⟨model.Name⟩)
    model.Term{variable = model.Name{"r"}}
    model.Term{literal = model.Literal{string = "a"}}
    "test")
expected: "failure"
```

#### unify two different references

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ []⟨model.Name⟩)
    model.Term{variable = model.Name{"r"}}
    model.Term{variable = model.Name{"s"}}
    "test")
expected: "failure"
```

#### unify null with a term containing it

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ [model.Name{"x"}])
    model.Term{variable = model.Name{"x"}}
    model.Term{list = [model.Term{variable = model.Name{"x"}}]}
    "test")
expected: "failure"
```

#### unify different literals

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ []⟨model.Name⟩)
    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}
    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}
    "test")
expected: "failure"
```

#### unify lists of different lengths

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ []⟨model.Name⟩)
    model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
    model.Term{
      list = [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
    "test")
expected: "failure"
```

#### unify records of different types

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ []⟨model.Name⟩)
    model.Term{
      record = model.Record{
        typeName = model.Name{"Person"},
        fields = [model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "a"}}}]}}
    model.Term{
      record = model.Record{
        typeName = model.Name{"Place"},
        fields = [model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "a"}}}]}}
    "test")
expected: "failure"
```

#### unify optional with empty optional

```
actual: eithers.either⟨hydra.core.errors.TermUnificationError⟩⟨typing.TermSubst⟩⟨string⟩
  (λ_:hydra.core.errors.TermUnificationError. "failure")
  (λts:typing.TermSubst. strings.concat
      [
        "{",
        strings.join
          ", "
          (lists.map⟨(model.Name, model.Term)⟩⟨string⟩
            (λp:(model.Name, model.Term). strings.concat
                [model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ p), ": ", print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ p)])
            (maps.toList⟨model.Name⟩⟨model.Term⟩ (typing.TermSubst/ ts))),
        "}"])
  (unification.unifyTerms
    (sets.fromList⟨model.Name⟩ [model.Name{"x"}])
    model.Term{optional = given model.Term{variable = model.Name{"x"}}}
    model.Term{optional = none⟨model.Term⟩}
    "test")
expected: "failure"
```
