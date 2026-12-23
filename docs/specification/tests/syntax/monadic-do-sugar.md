<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / monadic do sugar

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

### monadic do sugar

#### do either: two binds + result

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "do either { x := readFile path, y := decode x, y }")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.eithers.bind"}},
          argument = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"readFile"}},
              argument = model.Term{
                variable = model.Name{"path"}}}}}},
      argument = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"x"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.eithers.bind"}},
                  argument = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"decode"}},
                      argument = model.Term{
                        variable = model.Name{"x"}}}}}},
              argument = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"y"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"y"}}}}}}}}}}
```

#### do either: multi-line (newlines insignificant)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "do either {\n  x := readFile path,\n  y := decode x,\n  y\n}")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.eithers.bind"}},
          argument = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"readFile"}},
              argument = model.Term{
                variable = model.Name{"path"}}}}}},
      argument = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"x"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.eithers.bind"}},
                  argument = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"decode"}},
                      argument = model.Term{
                        variable = model.Name{"x"}}}}}},
              argument = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"y"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"y"}}}}}}}}}}
```

#### do optional: single bind

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "do optional { x := e, x }")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.optionals.bind"}},
          argument = model.Term{
            variable = model.Name{"e"}}}},
      argument = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"x"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            variable = model.Name{"x"}}}}}}
```

#### do effect: bare non-final clause uses wildcard binder

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "do effect { eff, r }")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.effects.bind"}},
          argument = model.Term{
            variable = model.Name{"eff"}}}},
      argument = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"_"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            variable = model.Name{"r"}}}}}}
```

#### do list: single result clause (no bind)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "do list { r }")
expected: print.model.term model.Term{variable = model.Name{"r"}}
```
