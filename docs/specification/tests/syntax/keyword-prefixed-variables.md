<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / keyword-prefixed variables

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

### keyword-prefixed variables

#### variable starting with 'true'

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "trueExpr")
expected: print.model.term model.Term{variable = model.Name{"trueExpr"}}
```

#### variable starting with 'false'

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "falseExpr")
expected: print.model.term model.Term{variable = model.Name{"falseExpr"}}
```

#### both as application arguments

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "f trueExpr falseExpr")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"f"}},
          argument = model.Term{
            variable = model.Name{"trueExpr"}}}},
      argument = model.Term{variable = model.Name{"falseExpr"}}}}
```

#### the 'true' literal is still a literal

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "f true")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"f"}},
      argument = model.Term{literal = model.Literal{boolean = true}}}}
```

#### the 'false' literal is still a literal

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "f false")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"f"}},
      argument = model.Term{literal = model.Literal{boolean = false}}}}
```
