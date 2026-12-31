<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.validate.model

Generated from the kernel test module `hydra.core.test.validate.model` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/validate/model.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.error.model as error.model
import hydra.core.graph as graph
import hydra.core.lib.lists as lists
import hydra.core.lib.maps as maps
import hydra.core.lib.optionals as optionals
import hydra.core.lib.sets as sets
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.paths as paths
import hydra.core.print.error.model as print.error.model
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
import hydra.core.validate.model as validate.model
import hydra.core.validation as validation
import hydra.core.variants as variants
```

## validate.core

### annotations

#### annotated term is valid

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

### case statements

#### all variants covered is valid

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          cases = model.CaseStatement{
            typeName = model.Name{"UnionMonomorphic"},
            default = none⟨model.Term⟩,
            cases = [
              model.CaseAlternative{
                name = model.Name{"bool"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"_"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}}}}},
              model.CaseAlternative{
                name = model.Name{"string"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"_"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 2:int32}}}}}},
              model.CaseAlternative{
                name = model.Name{"unit"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"_"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 3:int32}}}}}}]}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### default with no alternatives is valid

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          cases = model.CaseStatement{
            typeName = model.Name{"UnionMonomorphic"},
            default = given model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"_"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 0:int32}}}}},
            cases = []⟨model.CaseAlternative⟩}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### default with some alternatives is valid

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          cases = model.CaseStatement{
            typeName = model.Name{"UnionMonomorphic"},
            default = given model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"_"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 0:int32}}}}},
            cases = [
              model.CaseAlternative{
                name = model.Name{"bool"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"_"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}}}}}]}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### missing one variant with no default

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          cases = model.CaseStatement{
            typeName = model.Name{"UnionMonomorphic"},
            default = none⟨model.Term⟩,
            cases = [
              model.CaseAlternative{
                name = model.Name{"bool"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"_"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}}}}},
              model.CaseAlternative{
                name = model.Name{"string"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"_"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 2:int32}}}}}}]}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    missingCaseBranches = error.model.MissingCaseBranchesError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      typeName = model.Name{"UnionMonomorphic"},
      variantNames = [model.Name{"unit"}]}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### no alternatives and no default is an empty case statement

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          cases = model.CaseStatement{
            typeName = model.Name{"UnionMonomorphic"},
            default = none⟨model.Term⟩,
            cases = []⟨model.CaseAlternative⟩}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    emptyCaseStatement = error.model.EmptyCaseStatementError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      typeName = model.Name{"UnionMonomorphic"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### empty case on an unresolvable type name

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          cases = model.CaseStatement{
            typeName = model.Name{"NotAKnownUnion"},
            default = none⟨model.Term⟩,
            cases = []⟨model.CaseAlternative⟩}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    unresolvedNominalType = error.model.UnresolvedNominalTypeError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      typeName = model.Name{"NotAKnownUnion"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### alternative naming an unknown variant

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          cases = model.CaseStatement{
            typeName = model.Name{"UnionMonomorphic"},
            default = none⟨model.Term⟩,
            cases = [
              model.CaseAlternative{
                name = model.Name{"bool"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"_"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}}}}},
              model.CaseAlternative{
                name = model.Name{"string"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"_"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 2:int32}}}}}},
              model.CaseAlternative{
                name = model.Name{"unit"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"_"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 3:int32}}}}}},
              model.CaseAlternative{
                name = model.Name{"extra"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"_"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 4:int32}}}}}}]}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    unknownCaseAlternative = error.model.UnknownCaseAlternativeError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      typeName = model.Name{"UnionMonomorphic"},
      name = model.Name{"extra"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### missing and unknown alternatives together report the missing variants

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          cases = model.CaseStatement{
            typeName = model.Name{"UnionMonomorphic"},
            default = none⟨model.Term⟩,
            cases = [
              model.CaseAlternative{
                name = model.Name{"bool"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"_"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}}}}},
              model.CaseAlternative{
                name = model.Name{"extra"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"_"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 2:int32}}}}}}]}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    missingCaseBranches = error.model.MissingCaseBranchesError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      typeName = model.Name{"UnionMonomorphic"},
      variantNames = [model.Name{"string"}, model.Name{"unit"}]}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

### type annotation environment

#### type annotation referring to an enclosing lambda variable is valid

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = given model.Type{
                    annotated = model.AnnotatedType{
                      body = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      annotation = model.Term{
                        map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                            (λn:model.Name. model.Term{
                                variable = n})
                            map{
                              model.Name{"k"} = model.Term{variable = model.Name{"y"}}}}}},
                body = model.Term{
                  variable = model.Name{"x"}}}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### type annotation referring to an unbound variable

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = given model.Type{
                annotated = model.AnnotatedType{
                  body = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  annotation = model.Term{
                    map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                        (λn:model.Name. model.Term{
                            variable = n})
                        map{
                          model.Name{"k"} = model.Term{variable = model.Name{"unbound"}}}}}},
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"z"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"z"}}}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    undefinedTermVariable = error.model.UndefinedTermVariableError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      name = model.Name{"unbound"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### the lambda's own parameter is not in scope in its domain annotation

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = given model.Type{
                annotated = model.AnnotatedType{
                  body = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}},
                  annotation = model.Term{
                    map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                        (λn:model.Name. model.Term{
                            variable = n})
                        map{
                          model.Name{"k"} = model.Term{variable = model.Name{"x"}}}}}},
            body = model.Term{variable = model.Name{"x"}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    undefinedTermVariable = error.model.UndefinedTermVariableError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      name = model.Name{"x"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### a let binding's own name is not in scope in its type scheme annotation

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"a"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                typeScheme = given model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      annotated = model.AnnotatedType{
                        body = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}},
                        annotation = model.Term{
                          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                              (λn:model.Name. model.Term{
                                  variable = n})
                              map{
                                model.Name{"k"} = model.Term{variable = model.Name{"a"}}}}}},
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
            body = model.Term{variable = model.Name{"a"}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    undefinedTermVariable = error.model.UndefinedTermVariableError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      name = model.Name{"a"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### a type scheme annotation referring to an enclosing lambda variable is valid

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"a"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    typeScheme = given model.TypeScheme{
                        variables = []⟨model.Name⟩,
                        body = model.Type{
                          annotated = model.AnnotatedType{
                            body = model.Type{
                              literal = model.LiteralType{
                                integer = model.IntegerType{
                                  `int32`}}},
                            annotation = model.Term{
                              map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                                  (λn:model.Name. model.Term{
                                      variable = n})
                                  map{
                                    model.Name{"k"} = model.Term{variable = model.Name{"y"}}}}}},
                        constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}],
                body = model.Term{variable = model.Name{"a"}}}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### nested annotation terms are validated at every depth

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = given model.Type{
                    annotated = model.AnnotatedType{
                      body = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}},
                      annotation = model.Term{
                        map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                            (λn:model.Name. model.Term{
                                variable = n})
                            map{
                              model.Name{"k"} = model.Term{
                                lambda = model.Lambda{
                                  parameter = model.Name{"w"},
                                  domain = given model.Type{
                                      annotated = model.AnnotatedType{
                                        body = model.Type{
                                          literal = model.LiteralType{
                                            integer = model.IntegerType{
                                              `int32`}}},
                                        annotation = model.Term{
                                          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                                              (λn:model.Name. model.Term{
                                                  variable = n})
                                              map{
                                                model.Name{"k"} = model.Term{variable = model.Name{"y"}}}}}},
                                  body = model.Term{variable = model.Name{"w"}}}}}}}},
                body = model.Term{
                  variable = model.Name{"x"}}}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

### duplicate bindings

#### no bindings (literal)

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### single binding

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"x"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{variable = model.Name{"x"}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### distinct bindings

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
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
            body = model.Term{variable = model.Name{"x"}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### duplicate bindings at top level

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"x"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                typeScheme = none⟨model.TypeScheme⟩},
              model.Binding{
                name = model.Name{"x"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{variable = model.Name{"x"}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    duplicateBinding = error.model.DuplicateBindingError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      name = model.Name{"x"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### duplicate bindings in lambda body

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"f"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"a"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩},
                  model.Binding{
                    name = model.Name{"a"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{variable = model.Name{"a"}}}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    duplicateBinding = error.model.DuplicateBindingError{
      location = paths.SubtermPath{[paths.SubtermStep{lambdaBody}]},
      name = model.Name{"a"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### duplicate bindings in let body

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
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
                    typeScheme = none⟨model.TypeScheme⟩},
                  model.Binding{
                    name = model.Name{"y"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{variable = model.Name{"y"}}}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    duplicateBinding = error.model.DuplicateBindingError{
      location = paths.SubtermPath{[paths.SubtermStep{letBody}]},
      name = model.Name{"y"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### duplicate bindings in let binding value

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"x"},
                term = model.Term{
                  let = model.Let{
                    bindings = [
                      model.Binding{
                        name = model.Name{"a"},
                        term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                        typeScheme = none⟨model.TypeScheme⟩},
                      model.Binding{
                        name = model.Name{"a"},
                        term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                        typeScheme = none⟨model.TypeScheme⟩}],
                    body = model.Term{variable = model.Name{"a"}}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{variable = model.Name{"x"}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    duplicateBinding = error.model.DuplicateBindingError{
      location = paths.SubtermPath{[paths.SubtermStep{letBinding = model.Name{"x"}}]},
      name = model.Name{"a"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### same name in different scopes is valid

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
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
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{variable = model.Name{"x"}}}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

### duplicate fields

#### no fields (literal)

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### distinct record fields

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          record = model.Record{
            typeName = model.Name{"Point"},
            fields = [
              model.Field{
                name = model.Name{"x"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
              model.Field{
                name = model.Name{"y"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}]}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### duplicate record fields at top level

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          record = model.Record{
            typeName = model.Name{"Point"},
            fields = [
              model.Field{
                name = model.Name{"x"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
              model.Field{
                name = model.Name{"x"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}]}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    duplicateField = error.model.DuplicateFieldError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      name = model.Name{"x"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### duplicate fields in record inside lambda

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"f"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              record = model.Record{
                typeName = model.Name{"Point"},
                fields = [
                  model.Field{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
                  model.Field{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}]}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    duplicateField = error.model.DuplicateFieldError{
      location = paths.SubtermPath{[paths.SubtermStep{lambdaBody}]},
      name = model.Name{"x"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### duplicate fields in record inside let body

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"r"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              record = model.Record{
                typeName = model.Name{"Point"},
                fields = [
                  model.Field{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
                  model.Field{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}]}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    duplicateField = error.model.DuplicateFieldError{
      location = paths.SubtermPath{[paths.SubtermStep{letBody}]},
      name = model.Name{"x"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

### empty let bindings

#### let with bindings is valid

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"x"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{variable = model.Name{"x"}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### empty let bindings

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          let = model.Let{
            bindings = []⟨model.Binding⟩,
            body = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    emptyLetBindings = error.model.EmptyLetBindingsError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

### identity application

#### non-identity lambda application is valid

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          application = model.Application{
            function = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 2:int32}}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### identity lambda application

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          application = model.Application{
            function = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    unnecessaryIdentityApplication = error.model.UnnecessaryIdentityApplicationError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

### nominal terms

#### record with exactly the declared fields is valid

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          record = model.Record{
            typeName = model.Name{"Person"},
            fields = [
              model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "firstName"}}},
              model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "lastName"}}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### record missing declared fields

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          record = model.Record{
            typeName = model.Name{"Person"},
            fields = [model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "firstName"}}}]}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    missingRecordFields = error.model.MissingRecordFieldsError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      typeName = model.Name{"Person"},
      fieldNames = [model.Name{"age"}, model.Name{"lastName"}]}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### record with an undeclared field

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          record = model.Record{
            typeName = model.Name{"Person"},
            fields = [
              model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "firstName"}}},
              model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "lastName"}}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}},
              model.Field{name = model.Name{"extra"}, term = model.Term{literal = model.Literal{string = "extra"}}}]}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    extraRecordFields = error.model.ExtraRecordFieldsError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      typeName = model.Name{"Person"},
      fieldNames = [model.Name{"extra"}]}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### record of an unresolvable type name

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          record = model.Record{
            typeName = model.Name{"Nope"},
            fields = [
              model.Field{
                name = model.Name{"a"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}]}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    unresolvedNominalType = error.model.UnresolvedNominalTypeError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      typeName = model.Name{"Nope"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### injection into a declared variant is valid

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          inject = model.Injection{
            typeName = model.Name{"Number"},
            field = model.Field{
              name = model.Name{"int"},
              term = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 1:int32}}}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### injection into an undeclared variant

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          inject = model.Injection{
            typeName = model.Name{"Number"},
            field = model.Field{
              name = model.Name{"purple"},
              term = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 1:int32}}}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    undeclaredVariant = error.model.UndeclaredVariantError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      typeName = model.Name{"Number"},
      variantName = model.Name{"purple"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### injection into a record type

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          inject = model.Injection{
            typeName = model.Name{"Person"},
            field = model.Field{
              name = model.Name{"firstName"},
              term = model.Term{literal = model.Literal{string = "A"}}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    nominalTypeKindMismatch = error.model.NominalTypeKindMismatchError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      typeName = model.Name{"Person"},
      expectedVariant = variants.TypeVariant{
        `union`},
      actualVariant = variants.TypeVariant{
        `record`}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### record of a union type

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          record = model.Record{
            typeName = model.Name{"Number"},
            fields = [
              model.Field{
                name = model.Name{"int"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}]}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    nominalTypeKindMismatch = error.model.NominalTypeKindMismatchError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      typeName = model.Name{"Number"},
      expectedVariant = variants.TypeVariant{
        `record`},
      actualVariant = variants.TypeVariant{
        `union`}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### projection of a declared field is valid

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{project = model.Projection{typeName = model.Name{"Person"}, fieldName = model.Name{"firstName"}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### projection of an undeclared field

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{project = model.Projection{typeName = model.Name{"Person"}, fieldName = model.Name{"middleName"}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    unknownProjectedField = error.model.UnknownProjectedFieldError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      typeName = model.Name{"Person"},
      fieldName = model.Name{"middleName"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

### profile-aware behaviour

#### multi-error accumulation: two empty-let errors collected

```
actual: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
          (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
            (validate.model.term
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩
                    [model.Name{"hydra.core.error.model.InvalidTermError.emptyLetBindings"}],
                warningRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                maxErrors = 5:int32,
                maxWarnings = 5:int32}
              false
              testGraph.testGraph
              model.Term{
                let = model.Let{
                  bindings = []⟨model.Binding⟩,
                  body = model.Term{
                    let = model.Let{
                      bindings = []⟨model.Binding⟩,
                      body = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 0:int32}}}}}}}))))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λw:error.model.InvalidTermError. print.error.model.invalidTermError w)
          (validation.ValidationResult/warnings⟨error.model.InvalidTermError⟩
            (validate.model.term
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩
                    [model.Name{"hydra.core.error.model.InvalidTermError.emptyLetBindings"}],
                warningRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                maxErrors = 5:int32,
                maxWarnings = 5:int32}
              false
              testGraph.testGraph
              model.Term{
                let = model.Let{
                  bindings = []⟨model.Binding⟩,
                  body = model.Term{
                    let = model.Let{
                      bindings = []⟨model.Binding⟩,
                      body = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 0:int32}}}}}}}))))
      "]"))
expected: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
          (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
            validation.ValidationResult{
              errors = [
                error.model.InvalidTermError{
                  emptyLetBindings = error.model.EmptyLetBindingsError{
                    location = paths.SubtermPath{[]⟨paths.SubtermStep⟩}}},
                error.model.InvalidTermError{
                  emptyLetBindings = error.model.EmptyLetBindingsError{
                    location = paths.SubtermPath{[paths.SubtermStep{letBody}]}}}],
              warnings = []⟨error.model.InvalidTermError⟩}⟨error.model.InvalidTermError⟩)))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λw:error.model.InvalidTermError. print.error.model.invalidTermError w)
          (validation.ValidationResult/warnings⟨error.model.InvalidTermError⟩
            validation.ValidationResult{
              errors = [
                error.model.InvalidTermError{
                  emptyLetBindings = error.model.EmptyLetBindingsError{
                    location = paths.SubtermPath{[]⟨paths.SubtermStep⟩}}},
                error.model.InvalidTermError{
                  emptyLetBindings = error.model.EmptyLetBindingsError{
                    location = paths.SubtermPath{[paths.SubtermStep{letBody}]}}}],
              warnings = []⟨error.model.InvalidTermError⟩}⟨error.model.InvalidTermError⟩)))
      "]"))
```

#### warning classification: empty-let demoted to warnings

```
actual: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
          (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
            (validate.model.term
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                warningRules = sets.fromList⟨model.Name⟩
                    [model.Name{"hydra.core.error.model.InvalidTermError.emptyLetBindings"}],
                maxErrors = 5:int32,
                maxWarnings = 5:int32}
              false
              testGraph.testGraph
              model.Term{
                let = model.Let{
                  bindings = []⟨model.Binding⟩,
                  body = model.Term{
                    let = model.Let{
                      bindings = []⟨model.Binding⟩,
                      body = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 0:int32}}}}}}}))))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λw:error.model.InvalidTermError. print.error.model.invalidTermError w)
          (validation.ValidationResult/warnings⟨error.model.InvalidTermError⟩
            (validate.model.term
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                warningRules = sets.fromList⟨model.Name⟩
                    [model.Name{"hydra.core.error.model.InvalidTermError.emptyLetBindings"}],
                maxErrors = 5:int32,
                maxWarnings = 5:int32}
              false
              testGraph.testGraph
              model.Term{
                let = model.Let{
                  bindings = []⟨model.Binding⟩,
                  body = model.Term{
                    let = model.Let{
                      bindings = []⟨model.Binding⟩,
                      body = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 0:int32}}}}}}}))))
      "]"))
expected: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
          (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
            validation.ValidationResult{
              errors = []⟨error.model.InvalidTermError⟩,
              warnings = [
                error.model.InvalidTermError{
                  emptyLetBindings = error.model.EmptyLetBindingsError{
                    location = paths.SubtermPath{[]⟨paths.SubtermStep⟩}}},
                error.model.InvalidTermError{
                  emptyLetBindings = error.model.EmptyLetBindingsError{
                    location = paths.SubtermPath{[paths.SubtermStep{letBody}]}}}]}⟨error.model.InvalidTermError⟩)))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λw:error.model.InvalidTermError. print.error.model.invalidTermError w)
          (validation.ValidationResult/warnings⟨error.model.InvalidTermError⟩
            validation.ValidationResult{
              errors = []⟨error.model.InvalidTermError⟩,
              warnings = [
                error.model.InvalidTermError{
                  emptyLetBindings = error.model.EmptyLetBindingsError{
                    location = paths.SubtermPath{[]⟨paths.SubtermStep⟩}}},
                error.model.InvalidTermError{
                  emptyLetBindings = error.model.EmptyLetBindingsError{
                    location = paths.SubtermPath{[paths.SubtermStep{letBody}]}}}]}⟨error.model.InvalidTermError⟩)))
      "]"))
```

#### rule disabling: empty-let omitted from profile

```
actual: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
          (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
            (validate.model.term
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                warningRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                maxErrors = 5:int32,
                maxWarnings = 5:int32}
              false
              testGraph.testGraph
              model.Term{
                let = model.Let{
                  bindings = []⟨model.Binding⟩,
                  body = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}}))))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λw:error.model.InvalidTermError. print.error.model.invalidTermError w)
          (validation.ValidationResult/warnings⟨error.model.InvalidTermError⟩
            (validate.model.term
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                warningRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                maxErrors = 5:int32,
                maxWarnings = 5:int32}
              false
              testGraph.testGraph
              model.Term{
                let = model.Let{
                  bindings = []⟨model.Binding⟩,
                  body = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}}))))
      "]"))
expected: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
          (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
            validation.ValidationResult{errors = []⟨error.model.InvalidTermError⟩, warnings = []⟨error.model.InvalidTermError⟩}⟨error.model.InvalidTermError⟩)))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λw:error.model.InvalidTermError. print.error.model.invalidTermError w)
          (validation.ValidationResult/warnings⟨error.model.InvalidTermError⟩
            validation.ValidationResult{errors = []⟨error.model.InvalidTermError⟩, warnings = []⟨error.model.InvalidTermError⟩}⟨error.model.InvalidTermError⟩)))
      "]"))
```

#### maxErrors bound: only first error collected when maxErrors=1

```
actual: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
          (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
            (validate.model.term
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩
                    [model.Name{"hydra.core.error.model.InvalidTermError.emptyLetBindings"}],
                warningRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                maxErrors = 1:int32,
                maxWarnings = 5:int32}
              false
              testGraph.testGraph
              model.Term{
                let = model.Let{
                  bindings = []⟨model.Binding⟩,
                  body = model.Term{
                    let = model.Let{
                      bindings = []⟨model.Binding⟩,
                      body = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 0:int32}}}}}}}))))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λw:error.model.InvalidTermError. print.error.model.invalidTermError w)
          (validation.ValidationResult/warnings⟨error.model.InvalidTermError⟩
            (validate.model.term
              validation.ValidationProfile{
                errorRules = sets.fromList⟨model.Name⟩
                    [model.Name{"hydra.core.error.model.InvalidTermError.emptyLetBindings"}],
                warningRules = sets.fromList⟨model.Name⟩ []⟨model.Name⟩,
                maxErrors = 1:int32,
                maxWarnings = 5:int32}
              false
              testGraph.testGraph
              model.Term{
                let = model.Let{
                  bindings = []⟨model.Binding⟩,
                  body = model.Term{
                    let = model.Let{
                      bindings = []⟨model.Binding⟩,
                      body = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 0:int32}}}}}}}))))
      "]"))
expected: strings.concat2
  (strings.concat2
    "errors=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
          (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
            validation.ValidationResult{
              errors = [
                error.model.InvalidTermError{
                  emptyLetBindings = error.model.EmptyLetBindingsError{
                    location = paths.SubtermPath{[]⟨paths.SubtermStep⟩}}}],
              warnings = []⟨error.model.InvalidTermError⟩}⟨error.model.InvalidTermError⟩)))
      "]"))
  (strings.concat2
    " warnings=["
    (strings.concat2
      (strings.join
        ";"
        (lists.map⟨error.model.InvalidTermError⟩⟨string⟩
          (λw:error.model.InvalidTermError. print.error.model.invalidTermError w)
          (validation.ValidationResult/warnings⟨error.model.InvalidTermError⟩
            validation.ValidationResult{
              errors = [
                error.model.InvalidTermError{
                  emptyLetBindings = error.model.EmptyLetBindingsError{
                    location = paths.SubtermPath{[]⟨paths.SubtermStep⟩}}}],
              warnings = []⟨error.model.InvalidTermError⟩}⟨error.model.InvalidTermError⟩)))
      "]"))
```

### type-level rules

#### list of int32 is valid

```
actual: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTypeError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTypeError⟩
      (validate.model.type
        validate.model.kernelDefaultCoreProfile
        (graph.Graph/schemaTypes testGraph.testGraph)
        validation.ValidationResult{errors = []⟨error.model.InvalidTypeError⟩, warnings = []⟨error.model.InvalidTypeError⟩}⟨error.model.InvalidTypeError⟩
        sets.empty⟨model.Name⟩
        model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}})))
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
expected: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  none⟨error.model.InvalidTypeError⟩
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
```

#### void as a list element

```
actual: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTypeError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTypeError⟩
      (validate.model.type
        validate.model.kernelDefaultCoreProfile
        (graph.Graph/schemaTypes testGraph.testGraph)
        validation.ValidationResult{errors = []⟨error.model.InvalidTypeError⟩, warnings = []⟨error.model.InvalidTypeError⟩}⟨error.model.InvalidTypeError⟩
        sets.empty⟨model.Name⟩
        model.Type{list = model.Type{`void`}})))
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
expected: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  (given error.model.InvalidTypeError{
    voidInNonBottomPosition = error.model.VoidInNonBottomPositionError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩}}})
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
```

#### void as an optional payload

```
actual: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTypeError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTypeError⟩
      (validate.model.type
        validate.model.kernelDefaultCoreProfile
        (graph.Graph/schemaTypes testGraph.testGraph)
        validation.ValidationResult{errors = []⟨error.model.InvalidTypeError⟩, warnings = []⟨error.model.InvalidTypeError⟩}⟨error.model.InvalidTypeError⟩
        sets.empty⟨model.Name⟩
        model.Type{optional = model.Type{`void`}})))
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
expected: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  (given error.model.InvalidTypeError{
    voidInNonBottomPosition = error.model.VoidInNonBottomPositionError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩}}})
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
```

#### void as a map value

```
actual: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTypeError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTypeError⟩
      (validate.model.type
        validate.model.kernelDefaultCoreProfile
        (graph.Graph/schemaTypes testGraph.testGraph)
        validation.ValidationResult{errors = []⟨error.model.InvalidTypeError⟩, warnings = []⟨error.model.InvalidTypeError⟩}⟨error.model.InvalidTypeError⟩
        sets.empty⟨model.Name⟩
        model.Type{
          map = model.MapType{
            keys = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
            values = model.Type{`void`}}})))
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
expected: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  (given error.model.InvalidTypeError{
    voidInNonBottomPosition = error.model.VoidInNonBottomPositionError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩}}})
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
```

#### void as a pair component

```
actual: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTypeError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTypeError⟩
      (validate.model.type
        validate.model.kernelDefaultCoreProfile
        (graph.Graph/schemaTypes testGraph.testGraph)
        validation.ValidationResult{errors = []⟨error.model.InvalidTypeError⟩, warnings = []⟨error.model.InvalidTypeError⟩}⟨error.model.InvalidTypeError⟩
        sets.empty⟨model.Name⟩
        model.Type{
          pair = model.PairType{
            first = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
            second = model.Type{`void`}}})))
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
expected: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  (given error.model.InvalidTypeError{
    voidInNonBottomPosition = error.model.VoidInNonBottomPositionError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩}}})
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
```

#### void as a record field

```
actual: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTypeError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTypeError⟩
      (validate.model.type
        validate.model.kernelDefaultCoreProfile
        (graph.Graph/schemaTypes testGraph.testGraph)
        validation.ValidationResult{errors = []⟨error.model.InvalidTypeError⟩, warnings = []⟨error.model.InvalidTypeError⟩}⟨error.model.InvalidTypeError⟩
        sets.empty⟨model.Name⟩
        model.Type{record = [model.FieldType{name = model.Name{"a"}, type = model.Type{`void`}}]})))
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
expected: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  (given error.model.InvalidTypeError{
    voidInNonBottomPosition = error.model.VoidInNonBottomPositionError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩}}})
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
```

#### void as the left of an either is valid

```
actual: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTypeError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTypeError⟩
      (validate.model.type
        validate.model.kernelDefaultCoreProfile
        (graph.Graph/schemaTypes testGraph.testGraph)
        validation.ValidationResult{errors = []⟨error.model.InvalidTypeError⟩, warnings = []⟨error.model.InvalidTypeError⟩}⟨error.model.InvalidTypeError⟩
        sets.empty⟨model.Name⟩
        model.Type{
          either = model.EitherType{
            left = model.Type{`void`},
            right = model.Type{literal = model.LiteralType{`string`}}}})))
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
expected: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  none⟨error.model.InvalidTypeError⟩
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
```

#### void as the codomain of a function is valid

```
actual: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTypeError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTypeError⟩
      (validate.model.type
        validate.model.kernelDefaultCoreProfile
        (graph.Graph/schemaTypes testGraph.testGraph)
        validation.ValidationResult{errors = []⟨error.model.InvalidTypeError⟩, warnings = []⟨error.model.InvalidTypeError⟩}⟨error.model.InvalidTypeError⟩
        sets.empty⟨model.Name⟩
        model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            codomain = model.Type{`void`}}})))
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
expected: optionals.match⟨error.model.InvalidTypeError⟩⟨string⟩
  none⟨error.model.InvalidTypeError⟩
  "valid"
  (λe:error.model.InvalidTypeError. print.error.model.invalidTypeError e)
```

### unknown primitive

#### qualified reference to a bound (non-primitive) kernel term is valid

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{variable = model.Name{"hydra.core.constants.keyDescription"}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### unresolvable qualified name is an unknown primitive

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{variable = model.Name{"hydra.lib.nonexistent.foo"}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    unknownPrimitiveName = error.model.UnknownPrimitiveNameError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      name = model.Name{"hydra.lib.nonexistent.foo"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

### untyped term variable

#### unannotated lambda parameter is untyped in typed mode

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        true
        testGraph.testGraph
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{variable = model.Name{"x"}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (given error.model.InvalidTermError{
    untypedTermVariable = error.model.UntypedTermVariableError{
      location = paths.SubtermPath{[]⟨paths.SubtermStep⟩},
      name = model.Name{"x"}}})
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### unannotated lambda parameter is valid in untyped mode

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{variable = model.Name{"x"}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

### variable shadowing

#### lambda with fresh variable is valid

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{variable = model.Name{"x"}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### lambda shadows outer lambda

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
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
                  variable = model.Name{"x"}}}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```

#### let binding shadows lambda parameter

```
actual: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  (lists.head⟨error.model.InvalidTermError⟩
    (validation.ValidationResult/errors⟨error.model.InvalidTermError⟩
      (validate.model.term
        validate.model.kernelDefaultCoreProfile
        false
        testGraph.testGraph
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{variable = model.Name{"x"}}}}}})))
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
expected: optionals.match⟨error.model.InvalidTermError⟩⟨string⟩
  none⟨error.model.InvalidTermError⟩
  "valid"
  (λe:error.model.InvalidTermError. print.error.model.invalidTermError e)
```
