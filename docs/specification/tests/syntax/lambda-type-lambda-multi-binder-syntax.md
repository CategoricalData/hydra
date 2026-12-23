<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / lambda/type-lambda multi-binder syntax

Part of [hydra.core.test.syntax](../syntax.md).

Generated from the kernel test module `hydra.core.test.syntax` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/syntax.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.lib.lists as lists
import hydra.core.lib.literals as literals
import hydra.core.lib.maps as maps
import hydra.core.lib.optionals as optionals
import hydra.core.lib.sets as sets
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.packaging as packaging
import hydra.core.parse.core as core
import hydra.core.parse.packaging as parse.packaging
import hydra.core.parsing as parsing
import hydra.core.paths as paths
import hydra.core.positions as positions
import hydra.core.print.model as print.model
import hydra.core.print.packaging as print.packaging
import hydra.core.test.testTerms as testTerms
import hydra.core.test.testTypes as testTypes
import hydra.core.testing as testing
import hydra.core.typing as typing
```

### lambda/type-lambda multi-binder syntax

#### three directly-nested λ's collapse into one 'λa, b, c.'

```
actual: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"a"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"b"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"c"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                variable = model.Name{"a"}}}}}}}}
expected: "λa, b, c. a"
```

#### three directly-nested λ's round-trip

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"a"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"b"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"c"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"a"}}}}}}}}))
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"a"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"b"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"c"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                variable = model.Name{"a"}}}}}}}}
```

#### typed binders collapse with each binder keeping its own domain type

```
actual: print.model.term
  model.Term{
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
                `string`}},
          body = model.Term{
            variable = model.Name{"a"}}}}}}
expected: "λa:int32, b:string. a"
```

#### typed binders round-trip

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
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
                    `string`}},
              body = model.Term{
                variable = model.Name{"a"}}}}}}))
expected: print.model.term
  model.Term{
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
                `string`}},
          body = model.Term{
            variable = model.Name{"a"}}}}}}
```

#### λ nested under an annotation does NOT collapse across the annotation

```
actual: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"a"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        annotated = model.AnnotatedTerm{
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"b"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                variable = model.Name{"b"}}}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (model.Term{variable = model.Name{"description"}}, model.Term{literal = model.Literal{string = "inner"}})⟨model.Term⟩⟨model.Term⟩]}}}}}
expected: "λa. (λb. b)@{description = \"inner\"}"
```

#### λ nested under an annotation round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"a"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"b"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"b"}}}},
              annotation = model.Term{
                map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                    [
                      (model.Term{variable = model.Name{"description"}}, model.Term{literal = model.Literal{string = "inner"}})⟨model.Term⟩⟨model.Term⟩]}}}}}))
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"a"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        annotated = model.AnnotatedTerm{
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"b"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                variable = model.Name{"b"}}}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (model.Term{variable = model.Name{"description"}}, model.Term{literal = model.Literal{string = "inner"}})⟨model.Term⟩⟨model.Term⟩]}}}}}
```

#### three directly-nested Λ's collapse into one 'Λa, b, c.'

```
actual: print.model.term
  model.Term{
    typeLambda = model.TypeLambda{
      parameter = model.Name{"a"},
      body = model.Term{
        typeLambda = model.TypeLambda{
          parameter = model.Name{"b"},
          body = model.Term{
            typeLambda = model.TypeLambda{
              parameter = model.Name{"c"},
              body = model.Term{
                variable = model.Name{"a"}}}}}}}}
expected: "Λa, b, c. a"
```

#### three directly-nested Λ's round-trip

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        typeLambda = model.TypeLambda{
          parameter = model.Name{"a"},
          body = model.Term{
            typeLambda = model.TypeLambda{
              parameter = model.Name{"b"},
              body = model.Term{
                typeLambda = model.TypeLambda{
                  parameter = model.Name{"c"},
                  body = model.Term{
                    variable = model.Name{"a"}}}}}}}}))
expected: print.model.term
  model.Term{
    typeLambda = model.TypeLambda{
      parameter = model.Name{"a"},
      body = model.Term{
        typeLambda = model.TypeLambda{
          parameter = model.Name{"b"},
          body = model.Term{
            typeLambda = model.TypeLambda{
              parameter = model.Name{"c"},
              body = model.Term{
                variable = model.Name{"a"}}}}}}}}
```
