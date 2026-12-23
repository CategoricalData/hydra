<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / map/set literal disambiguation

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

### map/set literal disambiguation

#### empty map prints as 'map{}' (#857 R7)

```
actual: print.model.term model.Term{map = maps.empty⟨model.Term⟩⟨model.Term⟩}
expected: "map{}"
```

#### empty map round-trips to a map, not a set

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm (print.model.term model.Term{map = maps.empty⟨model.Term⟩⟨model.Term⟩}))
expected: print.model.term model.Term{map = maps.empty⟨model.Term⟩⟨model.Term⟩}
```

#### nonempty map prints as 'map{k = v}' (#857 R7)

```
actual: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (model.Term{literal = model.Literal{string = "k"}}, model.Term{literal = model.Literal{string = "v"}})⟨model.Term⟩⟨model.Term⟩]}
expected: "map{\"k\" = \"v\"}"
```

#### nonempty map round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (model.Term{literal = model.Literal{string = "k"}}, model.Term{literal = model.Literal{string = "v"}})⟨model.Term⟩⟨model.Term⟩]}))
expected: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (model.Term{literal = model.Literal{string = "k"}}, model.Term{literal = model.Literal{string = "v"}})⟨model.Term⟩⟨model.Term⟩]}
```

#### empty set prints as 'set{}' (#857 R7)

```
actual: print.model.term model.Term{set = sets.empty⟨model.Term⟩}
expected: "set{}"
```

#### empty set round-trips to a set, not a map

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm (print.model.term model.Term{set = sets.empty⟨model.Term⟩}))
expected: print.model.term model.Term{set = sets.empty⟨model.Term⟩}
```
