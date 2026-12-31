<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / lazy parameter syntax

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

### lazy parameter syntax

#### ifElse: lazy then/else branches print with 'lazy' keyword

```
actual: print.model.termSignature
  typing.TermSignature{
    typeParameters = [typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨model.TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"p"},
        description = none⟨string⟩,
        type = model.Type{literal = model.LiteralType{`boolean`}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"t"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"x"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"f"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"x"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"x"}},
      annotations = none⟨map model.Name model.Term⟩}}
expected: "∀x. boolean → lazy x → lazy x → x"
```

#### ifElse: lazy then/else branches round-trip

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig2:typing.TermSignature. print.model.termSignature sig2)
  (core.parseTermSignature
    (print.model.termSignature
      typing.TermSignature{
        typeParameters = [typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨model.TypeClassConstraint⟩}],
        parameters = [
          typing.Parameter{
            name = given model.Name{"p"},
            description = none⟨string⟩,
            type = model.Type{literal = model.LiteralType{`boolean`}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩},
          typing.Parameter{
            name = given model.Name{"t"},
            description = none⟨string⟩,
            type = model.Type{variable = model.Name{"x"}},
            isLazy = true,
            annotations = none⟨map model.Name model.Term⟩},
          typing.Parameter{
            name = given model.Name{"f"},
            description = none⟨string⟩,
            type = model.Type{variable = model.Name{"x"}},
            isLazy = true,
            annotations = none⟨map model.Name model.Term⟩}],
        result = typing.Result{
          description = none⟨string⟩,
          type = model.Type{variable = model.Name{"x"}},
          annotations = none⟨map model.Name model.Term⟩}}))
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = [typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨model.TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"p"},
        description = none⟨string⟩,
        type = model.Type{literal = model.LiteralType{`boolean`}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"t"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"x"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"f"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"x"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"x"}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### findWithDefault: lazy default value prints with 'lazy' keyword

```
actual: print.model.termSignature
  typing.TermSignature{
    typeParameters = [
      typing.TypeParameter{name = model.Name{"k"}, constraints = []⟨model.TypeClassConstraint⟩},
      typing.TypeParameter{name = model.Name{"v"}, constraints = []⟨model.TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"def"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"v"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"key"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"k"}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"m"},
        description = none⟨string⟩,
        type = model.Type{
          application = model.ApplicationType{
            function = model.Type{
              application = model.ApplicationType{
                function = model.Type{
                  variable = model.Name{"Map"}},
                argument = model.Type{
                  variable = model.Name{"k"}}}},
            argument = model.Type{
              variable = model.Name{"v"}}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"v"}},
      annotations = none⟨map model.Name model.Term⟩}}
expected: "∀k, v. lazy v → k → Map k v → v"
```

#### findWithDefault: lazy default value round-trips

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig2:typing.TermSignature. print.model.termSignature sig2)
  (core.parseTermSignature
    (print.model.termSignature
      typing.TermSignature{
        typeParameters = [
          typing.TypeParameter{name = model.Name{"k"}, constraints = []⟨model.TypeClassConstraint⟩},
          typing.TypeParameter{name = model.Name{"v"}, constraints = []⟨model.TypeClassConstraint⟩}],
        parameters = [
          typing.Parameter{
            name = given model.Name{"def"},
            description = none⟨string⟩,
            type = model.Type{variable = model.Name{"v"}},
            isLazy = true,
            annotations = none⟨map model.Name model.Term⟩},
          typing.Parameter{
            name = given model.Name{"key"},
            description = none⟨string⟩,
            type = model.Type{variable = model.Name{"k"}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩},
          typing.Parameter{
            name = given model.Name{"m"},
            description = none⟨string⟩,
            type = model.Type{
              application = model.ApplicationType{
                function = model.Type{
                  application = model.ApplicationType{
                    function = model.Type{
                      variable = model.Name{"Map"}},
                    argument = model.Type{
                      variable = model.Name{"k"}}}},
                argument = model.Type{
                  variable = model.Name{"v"}}}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩}],
        result = typing.Result{
          description = none⟨string⟩,
          type = model.Type{variable = model.Name{"v"}},
          annotations = none⟨map model.Name model.Term⟩}}))
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = [
      typing.TypeParameter{name = model.Name{"k"}, constraints = []⟨model.TypeClassConstraint⟩},
      typing.TypeParameter{name = model.Name{"v"}, constraints = []⟨model.TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"def"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"v"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"key"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"k"}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"m"},
        description = none⟨string⟩,
        type = model.Type{
          application = model.ApplicationType{
            function = model.Type{
              application = model.ApplicationType{
                function = model.Type{
                  variable = model.Name{"Map"}},
                argument = model.Type{
                  variable = model.Name{"k"}}}},
            argument = model.Type{
              variable = model.Name{"v"}}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"v"}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### optionals.match: lazy default value prints with 'lazy' keyword

```
actual: print.model.termSignature
  typing.TermSignature{
    typeParameters = [
      typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨model.TypeClassConstraint⟩},
      typing.TypeParameter{name = model.Name{"y"}, constraints = []⟨model.TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"m"},
        description = none⟨string⟩,
        type = model.Type{optional = model.Type{variable = model.Name{"x"}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"def"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"y"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"f"},
        description = none⟨string⟩,
        type = model.Type{
          function = model.FunctionType{
            domain = model.Type{variable = model.Name{"x"}},
            codomain = model.Type{variable = model.Name{"y"}}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"y"}},
      annotations = none⟨map model.Name model.Term⟩}}
expected: "∀x, y. optional x → lazy y → (x → y) → y"
```

#### optionals.match: lazy default value round-trips

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig2:typing.TermSignature. print.model.termSignature sig2)
  (core.parseTermSignature
    (print.model.termSignature
      typing.TermSignature{
        typeParameters = [
          typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨model.TypeClassConstraint⟩},
          typing.TypeParameter{name = model.Name{"y"}, constraints = []⟨model.TypeClassConstraint⟩}],
        parameters = [
          typing.Parameter{
            name = given model.Name{"m"},
            description = none⟨string⟩,
            type = model.Type{optional = model.Type{variable = model.Name{"x"}}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩},
          typing.Parameter{
            name = given model.Name{"def"},
            description = none⟨string⟩,
            type = model.Type{variable = model.Name{"y"}},
            isLazy = true,
            annotations = none⟨map model.Name model.Term⟩},
          typing.Parameter{
            name = given model.Name{"f"},
            description = none⟨string⟩,
            type = model.Type{
              function = model.FunctionType{
                domain = model.Type{variable = model.Name{"x"}},
                codomain = model.Type{variable = model.Name{"y"}}}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩}],
        result = typing.Result{
          description = none⟨string⟩,
          type = model.Type{variable = model.Name{"y"}},
          annotations = none⟨map model.Name model.Term⟩}}))
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = [
      typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨model.TypeClassConstraint⟩},
      typing.TypeParameter{name = model.Name{"y"}, constraints = []⟨model.TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"m"},
        description = none⟨string⟩,
        type = model.Type{optional = model.Type{variable = model.Name{"x"}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"def"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"y"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"f"},
        description = none⟨string⟩,
        type = model.Type{
          function = model.FunctionType{
            domain = model.Type{variable = model.Name{"x"}},
            codomain = model.Type{variable = model.Name{"y"}}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"y"}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### no lazy parameters: no 'lazy' keyword appears

```
actual: print.model.termSignature
  typing.TermSignature{
    typeParameters = [typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨model.TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"p"},
        description = none⟨string⟩,
        type = model.Type{literal = model.LiteralType{`boolean`}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"q"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"x"}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"x"}},
      annotations = none⟨map model.Name model.Term⟩}}
expected: "∀x. boolean → x → x"
```

#### no lazy parameters: round-trips cleanly

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig2:typing.TermSignature. print.model.termSignature sig2)
  (core.parseTermSignature
    (print.model.termSignature
      typing.TermSignature{
        typeParameters = [typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨model.TypeClassConstraint⟩}],
        parameters = [
          typing.Parameter{
            name = given model.Name{"p"},
            description = none⟨string⟩,
            type = model.Type{literal = model.LiteralType{`boolean`}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩},
          typing.Parameter{
            name = given model.Name{"q"},
            description = none⟨string⟩,
            type = model.Type{variable = model.Name{"x"}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩}],
        result = typing.Result{
          description = none⟨string⟩,
          type = model.Type{variable = model.Name{"x"}},
          annotations = none⟨map model.Name model.Term⟩}}))
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = [typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨model.TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"p"},
        description = none⟨string⟩,
        type = model.Type{literal = model.LiteralType{`boolean`}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"q"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"x"}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"x"}},
      annotations = none⟨map model.Name model.Term⟩}}
```
