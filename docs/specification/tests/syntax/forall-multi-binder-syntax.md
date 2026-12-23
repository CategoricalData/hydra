<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / forall multi-binder syntax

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

### forall multi-binder syntax

#### single binder: prints as 'forall a.' (unaffected by collapsing)

```
actual: print.model.type
  model.Type{forall = model.ForallType{parameter = model.Name{"a"}, body = model.Type{variable = model.Name{"a"}}}}
expected: "forall a. a"
```

#### single binder: round-trips

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType
    (print.model.type
      model.Type{forall = model.ForallType{parameter = model.Name{"a"}, body = model.Type{variable = model.Name{"a"}}}}))
expected: print.model.type
  model.Type{forall = model.ForallType{parameter = model.Name{"a"}, body = model.Type{variable = model.Name{"a"}}}}
```

#### three directly-nested foralls collapse into one 'forall a, b, c.'

```
actual: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"a"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"b"},
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"c"},
              body = model.Type{
                variable = model.Name{"a"}}}}}}}}
expected: "forall a, b, c. a"
```

#### three directly-nested foralls round-trip

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType
    (print.model.type
      model.Type{
        forall = model.ForallType{
          parameter = model.Name{"a"},
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"b"},
              body = model.Type{
                forall = model.ForallType{
                  parameter = model.Name{"c"},
                  body = model.Type{
                    variable = model.Name{"a"}}}}}}}}))
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"a"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"b"},
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"c"},
              body = model.Type{
                variable = model.Name{"a"}}}}}}}}
```

#### forall nested under an annotation does NOT collapse across the annotation

```
actual: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"a"},
      body = model.Type{
        annotated = model.AnnotatedType{
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"b"},
              body = model.Type{
                variable = model.Name{"b"}}}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}}
expected: "forall a. (forall b. b)@{tag = \"x\"}"
```

#### forall nested under an annotation round-trips

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType
    (print.model.type
      model.Type{
        forall = model.ForallType{
          parameter = model.Name{"a"},
          body = model.Type{
            annotated = model.AnnotatedType{
              body = model.Type{
                forall = model.ForallType{
                  parameter = model.Name{"b"},
                  body = model.Type{
                    variable = model.Name{"b"}}}},
              annotation = model.Term{
                map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                    [
                      (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}}))
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"a"},
      body = model.Type{
        annotated = model.AnnotatedType{
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"b"},
              body = model.Type{
                variable = model.Name{"b"}}}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}}
```

#### 'forall' with one binder parses to Type.forall

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "forall a. a")
expected: print.model.type
  model.Type{forall = model.ForallType{parameter = model.Name{"a"}, body = model.Type{variable = model.Name{"a"}}}}
```

#### '∀' with one binder parses to the same Type.forall

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "∀a. a")
expected: print.model.type
  model.Type{forall = model.ForallType{parameter = model.Name{"a"}, body = model.Type{variable = model.Name{"a"}}}}
```

#### 'forall' with several binders parses to a nested Type.forall chain

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "forall a, b, c. a")
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"a"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"b"},
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"c"},
              body = model.Type{
                variable = model.Name{"a"}}}}}}}}
```

#### '∀' with several binders parses to the same chain

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "∀a, b, c. a")
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"a"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"b"},
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"c"},
              body = model.Type{
                variable = model.Name{"a"}}}}}}}}
```

#### a type definition's '∀a.' header parses to the same Type.forall as 'forall a.'

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.forall\n\ntype Track = ∀a. record{id: a, items: list a}")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.forall\n\ntype Track = forall a. record{id: a, items: list a}")
```

#### a type definition's '∀a.' header parses to the same Type.forall as a declared parameter

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.forall\n\ntype Track = ∀a. record{id: a, items: list a}")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.forall\n\ntype Track a = record{id: a, items: list a}")
```

#### declared parameters stay outermost before a '∀' header's variables

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.forall\n\ntype Pair a = ∀b. record{first: a, second: b}")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.forall\n\ntype Pair = forall a, b. record{first: a, second: b}")
```
