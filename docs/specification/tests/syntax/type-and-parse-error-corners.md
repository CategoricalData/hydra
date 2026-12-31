<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / type and parse-error corners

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

### type and parse-error corners

#### type precedence: → is right-associative and type application binds tighter: list a → b → c

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "list a -> (b -> c)")
expected: "list a → b → c"
```

#### type precedence: a forall inside a function codomain parses without parentheses (binder body extends right)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "a → forall b. b")
expected: "a → (forall b. b)"
```

#### parse error precedence: a numeric suffix must abut the digits

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "parse error")
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "42 :int32")
expected: "parse error"
```

#### parse error precedence: a binary operator must be surrounded by whitespace

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "parse error")
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a +b")
expected: "parse error"
```

#### parse error precedence: a projection chain must be applied to an argument

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "parse error")
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "Person/info/email")
expected: "parse error"
```
