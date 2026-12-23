<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / parameter and result annotations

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

### parameter and result annotations

#### a parameter's and the result's annotations print after their types

```
actual: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = given "the input",
        type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
        isLazy = false,
        annotations = given (maps.fromList⟨model.Name⟩⟨model.Term⟩
            [(model.Name{"tag"}, model.Term{literal = model.Literal{string = "x"}})⟨model.Name⟩⟨model.Term⟩])}],
    result = typing.Result{
      description = given "the output",
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = none⟨map model.Name model.Term⟩}}
expected: "int32 @{description = \"the input\", tag = \"x\"} → string @{description = \"the output\"}"
```

#### a parameter's and the result's annotations round-trip

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig2:typing.TermSignature. print.model.termSignature sig2)
  (core.parseTermSignature
    (print.model.termSignature
      typing.TermSignature{
        typeParameters = []⟨typing.TypeParameter⟩,
        parameters = [
          typing.Parameter{
            name = given model.Name{"x"},
            description = given "the input",
            type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
            isLazy = false,
            annotations = given (maps.fromList⟨model.Name⟩⟨model.Term⟩
                [(model.Name{"tag"}, model.Term{literal = model.Literal{string = "x"}})⟨model.Name⟩⟨model.Term⟩])}],
        result = typing.Result{
          description = given "the output",
          type = model.Type{literal = model.LiteralType{`string`}},
          annotations = none⟨map model.Name model.Term⟩}}))
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = given "the input",
        type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
        isLazy = false,
        annotations = given (maps.fromList⟨model.Name⟩⟨model.Term⟩
            [(model.Name{"tag"}, model.Term{literal = model.Literal{string = "x"}})⟨model.Name⟩⟨model.Term⟩])}],
    result = typing.Result{
      description = given "the output",
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### an annotated parameter type prints in parentheses

```
actual: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = none⟨string⟩,
        type = model.Type{
          annotated = model.AnnotatedType{
            body = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            annotation = model.Term{
              map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                  [
                    (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = none⟨map model.Name model.Term⟩}}
expected: "(int32@{tag = \"x\"}) → string"
```

#### an annotated parameter type round-trips as the type's annotation

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig2:typing.TermSignature. print.model.termSignature sig2)
  (core.parseTermSignature
    (print.model.termSignature
      typing.TermSignature{
        typeParameters = []⟨typing.TypeParameter⟩,
        parameters = [
          typing.Parameter{
            name = given model.Name{"x"},
            description = none⟨string⟩,
            type = model.Type{
              annotated = model.AnnotatedType{
                body = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                annotation = model.Term{
                  map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                      [
                        (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩}],
        result = typing.Result{
          description = none⟨string⟩,
          type = model.Type{literal = model.LiteralType{`string`}},
          annotations = none⟨map model.Name model.Term⟩}}))
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = none⟨string⟩,
        type = model.Type{
          annotated = model.AnnotatedType{
            body = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            annotation = model.Term{
              map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                  [
                    (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### a trailing annotation after a type argument annotates the parameter

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig:typing.TermSignature. print.model.termSignature sig)
  (core.parseTermSignature "list int32 @{tag = \"x\"} -> string")
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = none⟨string⟩,
        type = model.Type{
          list = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}},
        isLazy = false,
        annotations = given (maps.fromList⟨model.Name⟩⟨model.Term⟩
            [(model.Name{"tag"}, model.Term{literal = model.Literal{string = "x"}})⟨model.Name⟩⟨model.Term⟩])}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### a parenthesized trailing annotation annotates the type

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig:typing.TermSignature. print.model.termSignature sig)
  (core.parseTermSignature "(list int32 @{tag = \"x\"}) -> string")
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = none⟨string⟩,
        type = model.Type{
          list = model.Type{
            annotated = model.AnnotatedType{
              body = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}},
              annotation = model.Term{
                map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                    [
                      (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### an annotation followed by another type argument annotates that argument

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig:typing.TermSignature. print.model.termSignature sig)
  (core.parseTermSignature "map int32 @{tag = \"x\"} string -> string")
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = none⟨string⟩,
        type = model.Type{
          map = model.MapType{
            keys = model.Type{
              annotated = model.AnnotatedType{
                body = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                annotation = model.Term{
                  map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                      [
                        (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}},
            values = model.Type{literal = model.LiteralType{`string`}}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### a trailing annotation on the result annotates the result

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig:typing.TermSignature. print.model.termSignature sig)
  (core.parseTermSignature "int32 -> string @{tag = \"y\"}")
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = none⟨string⟩,
        type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = given (maps.fromList⟨model.Name⟩⟨model.Term⟩
          [(model.Name{"tag"}, model.Term{literal = model.Literal{string = "y"}})⟨model.Name⟩⟨model.Term⟩])}}
```

#### the description key is lifted into the parameter's description field

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig:typing.TermSignature.
    let mp:(optional typing.Parameter) := lists.head⟨typing.Parameter⟩
        (typing.TermSignature/parameters sig)
    in strings.concat
      [
        optionals.withDefault⟨string⟩
          "none"
          (optionals.bind⟨typing.Parameter⟩⟨string⟩ mp (λp:typing.Parameter. typing.Parameter/description p)),
        ", ",
        optionals.match⟨map model.Name model.Term⟩⟨string⟩
          (optionals.bind⟨typing.Parameter⟩⟨map model.Name model.Term⟩ mp (λp:typing.Parameter. typing.Parameter/annotations p))
          "no other annotations"
          (λm:map model.Name model.Term. "other annotations")])
  (core.parseTermSignature "int32 @{description = \"d\"} -> string")
expected: "d, no other annotations"
```

#### a parameter annotation which is not a map is rejected

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. "rejected")
  (λsig:typing.TermSignature. "accepted")
  (core.parseTermSignature "int32 @foo -> string")
expected: "rejected"
```

#### a primitive's parameter and result annotations round-trip

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.pann\n\nprimitive f (x: int32 @{tag = \"x\"}) : string @{tag = \"y\"}")
expected: "# hydra-syntax: 2\nmodule test.pann\n\nimport hydra.core.model as model\nimport hydra.core.packaging as packaging\nimport hydra.core.typing as typing\n\nprimitive f : (x: int32 @{tag = \"x\"}) → string @{tag = \"y\"}"
```
