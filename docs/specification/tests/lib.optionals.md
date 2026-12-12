<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.optionals

Generated from the kernel test module `hydra.core.test.lib.optionals` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/optionals.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.literals as literals
import hydra.core.lib.logic as logic
import hydra.core.lib.math as math
import hydra.core.lib.optionals as optionals
import hydra.core.lib.ordering as ordering
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.testing as testing
```

## hydra.core.lib.optionals primitives

### appliesFunctionWhenBothGiven

#### both given

**Provisions**: `model.Name{"hydra.core.lib.optionals.apply.appliesFunctionWhenBothGiven"}`

```
actual: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx)
  (optionals.apply⟨int32⟩⟨int32⟩ (given (λx:int32. math.add⟨int32⟩ 3:int32 x)) (given 5:int32))
expected: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx) (given 8:int32)
```

#### none function

**Provisions**: `model.Name{"hydra.core.lib.optionals.apply.appliesFunctionWhenBothGiven"}`

```
actual: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx)
  (optionals.apply⟨int32⟩⟨int32⟩ none⟨int32 → int32⟩ (given 5:int32))
expected: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx) none⟨int32⟩
```

#### none value

**Provisions**: `model.Name{"hydra.core.lib.optionals.apply.appliesFunctionWhenBothGiven"}`

```
actual: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx)
  (optionals.apply⟨int32⟩⟨int32⟩ (given (λx:int32. math.add⟨int32⟩ 3:int32 x)) none⟨int32⟩)
expected: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx) none⟨int32⟩
```

### chainsOnGivenPropagatesNone

#### given to given

**Provisions**: `model.Name{"hydra.core.lib.optionals.bind.chainsOnGivenPropagatesNone"}`

```
actual: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx)
  (optionals.bind⟨int32⟩⟨int32⟩ (given 5:int32) (λx:int32. given (math.mul⟨int32⟩ x 2:int32)))
expected: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx) (given 10:int32)
```

#### none to none

**Provisions**: `model.Name{"hydra.core.lib.optionals.bind.chainsOnGivenPropagatesNone"}`

```
actual: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx)
  (optionals.bind⟨int32⟩⟨int32⟩ none⟨int32⟩ (λx:int32. given (math.mul⟨int32⟩ x 2:int32)))
expected: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx) none⟨int32⟩
```

### kleisliComposesShortCircuitingOnNone

#### both succeed

**Provisions**: `model.Name{"hydra.core.lib.optionals.compose.kleisliComposesShortCircuitingOnNone"}`

```
actual: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx)
  (optionals.compose⟨int32⟩⟨int32⟩⟨int32⟩
    (λx:int32. logic.ifElse⟨optional int32⟩ (ordering.lte⟨int32⟩ x 5:int32) (given (math.add⟨int32⟩ x 1:int32)) none⟨int32⟩)
    (λy:int32. logic.ifElse⟨optional int32⟩ (ordering.gte⟨int32⟩ y 5:int32) (given (math.mul⟨int32⟩ y 2:int32)) none⟨int32⟩)
    5:int32)
expected: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx) (given 12:int32)
```

#### first fails

**Provisions**: `model.Name{"hydra.core.lib.optionals.compose.kleisliComposesShortCircuitingOnNone"}`

```
actual: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx)
  (optionals.compose⟨int32⟩⟨int32⟩⟨int32⟩
    (λx:int32. logic.ifElse⟨optional int32⟩ (ordering.lte⟨int32⟩ x 5:int32) (given (math.add⟨int32⟩ x 1:int32)) none⟨int32⟩)
    (λy:int32. logic.ifElse⟨optional int32⟩ (ordering.gte⟨int32⟩ y 5:int32) (given (math.mul⟨int32⟩ y 2:int32)) none⟨int32⟩)
    10:int32)
expected: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx) none⟨int32⟩
```

#### second fails

**Provisions**: `model.Name{"hydra.core.lib.optionals.compose.kleisliComposesShortCircuitingOnNone"}`

```
actual: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx)
  (optionals.compose⟨int32⟩⟨int32⟩⟨int32⟩
    (λx:int32. logic.ifElse⟨optional int32⟩ (ordering.lte⟨int32⟩ x 5:int32) (given (math.add⟨int32⟩ x 1:int32)) none⟨int32⟩)
    (λy:int32. logic.ifElse⟨optional int32⟩ (ordering.gte⟨int32⟩ y 5:int32) (given (math.mul⟨int32⟩ y 2:int32)) none⟨int32⟩)
    3:int32)
expected: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx) none⟨int32⟩
```

### wrapsValueAsPresent

#### wraps integer

**Provisions**: `model.Name{"hydra.core.lib.optionals.given.wrapsValueAsPresent"}`

```
actual: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx)
  (optionals.given⟨int32⟩ 42:int32)
expected: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx) (given 42:int32)
```

#### wraps string

**Provisions**: `model.Name{"hydra.core.lib.optionals.given.wrapsValueAsPresent"}`

```
actual: (λmx:optional string. print.model.optional⟨string⟩ (λs:string. literals.printString s) mx)
  (optionals.given⟨string⟩ "hello")
expected: (λmx:optional string. print.model.optional⟨string⟩ (λs:string. literals.printString s) mx) (given "hello")
```

### keepsPresentValuesPreservingOrder

#### keeps present values

**Provisions**: `model.Name{"hydra.core.lib.optionals.givens.keepsPresentValuesPreservingOrder"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (optionals.givens⟨int32⟩ [given 1:int32, none⟨int32⟩, given 3:int32])
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) [1:int32, 3:int32]
```

#### single given

**Provisions**: `model.Name{"hydra.core.lib.optionals.givens.keepsPresentValuesPreservingOrder"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (optionals.givens⟨int32⟩ [given 5:int32])
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) [5:int32]
```

#### all none

**Provisions**: `model.Name{"hydra.core.lib.optionals.givens.keepsPresentValuesPreservingOrder"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (optionals.givens⟨int32⟩ [none⟨int32⟩, none⟨int32⟩])
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) []⟨int32⟩
```

#### empty list

**Provisions**: `model.Name{"hydra.core.lib.optionals.givens.keepsPresentValuesPreservingOrder"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (optionals.givens⟨int32⟩ []⟨optional int32⟩)
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) []⟨int32⟩
```

### testsPresentVariant

#### given value

**Provisions**: `model.Name{"hydra.core.lib.optionals.isGiven.testsPresentVariant"}`

```
actual: (λb:boolean. literals.printBoolean b) (optionals.isGiven⟨int32⟩ (given 42:int32))
expected: (λb:boolean. literals.printBoolean b) true
```

#### none

**Provisions**: `model.Name{"hydra.core.lib.optionals.isGiven.testsPresentVariant"}`

```
actual: (λb:boolean. literals.printBoolean b) (optionals.isGiven⟨unit⟩ none⟨unit⟩)
expected: (λb:boolean. literals.printBoolean b) false
```

### testsAbsentVariant

#### given value

**Provisions**: `model.Name{"hydra.core.lib.optionals.isNone.testsAbsentVariant"}`

```
actual: (λb:boolean. literals.printBoolean b) (optionals.isNone⟨int32⟩ (given 42:int32))
expected: (λb:boolean. literals.printBoolean b) false
```

#### none

**Provisions**: `model.Name{"hydra.core.lib.optionals.isNone.testsAbsentVariant"}`

```
actual: (λb:boolean. literals.printBoolean b) (optionals.isNone⟨unit⟩ none⟨unit⟩)
expected: (λb:boolean. literals.printBoolean b) true
```

### mapsGivenLeavesNoneUnchanged

#### maps given value

**Provisions**: `model.Name{"hydra.core.lib.optionals.map.mapsGivenLeavesNoneUnchanged"}`

```
actual: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx)
  (optionals.map⟨int32⟩⟨int32⟩ (λx:int32. math.mul⟨int32⟩ x 2:int32) (given 5:int32))
expected: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx) (given 10:int32)
```

#### none unchanged

**Provisions**: `model.Name{"hydra.core.lib.optionals.map.mapsGivenLeavesNoneUnchanged"}`

```
actual: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx)
  (optionals.map⟨int32⟩⟨int32⟩ (λx:int32. math.mul⟨int32⟩ x 2:int32) none⟨int32⟩)
expected: (λmx:optional int32. print.model.optional⟨int32⟩ (λn:int32. literals.printInt32 n) mx) none⟨int32⟩
```

### filtersAndTransformsKeepingGiven

#### filter and transform

**Provisions**: `model.Name{"hydra.core.lib.optionals.mapOptional.filtersAndTransformsKeepingGiven"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (optionals.mapOptional⟨int32⟩⟨int32⟩
    (λx:int32. logic.ifElse⟨optional int32⟩ (ordering.gt⟨int32⟩ x 2:int32) (given (math.mul⟨int32⟩ x 2:int32)) none⟨int32⟩)
    [1:int32, 2:int32, 3:int32, 4:int32, 5:int32])
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) [6:int32, 8:int32, 10:int32]
```

#### empty result

**Provisions**: `model.Name{"hydra.core.lib.optionals.mapOptional.filtersAndTransformsKeepingGiven"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (optionals.mapOptional⟨int32⟩⟨int32⟩
    (λx:int32. logic.ifElse⟨optional int32⟩ (ordering.gt⟨int32⟩ x 2:int32) (given (math.mul⟨int32⟩ x 2:int32)) none⟨int32⟩)
    [1:int32, 2:int32])
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) []⟨int32⟩
```

#### empty input

**Provisions**: `model.Name{"hydra.core.lib.optionals.mapOptional.filtersAndTransformsKeepingGiven"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (optionals.mapOptional⟨int32⟩⟨int32⟩
    (λx:int32. logic.ifElse⟨optional int32⟩ (ordering.gt⟨int32⟩ x 2:int32) (given (math.mul⟨int32⟩ x 2:int32)) none⟨int32⟩)
    []⟨int32⟩)
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) []⟨int32⟩
```

### eliminatesByVariant

#### given applies function

**Provisions**: `model.Name{"hydra.core.lib.optionals.match.eliminatesByVariant"}`

```
actual: (λn:int32. literals.printInt32 n)
  (optionals.match⟨int32⟩⟨int32⟩ (given 5:int32) 0:int32 (λx:int32. math.mul⟨int32⟩ x 2:int32))
expected: (λn:int32. literals.printInt32 n) 10:int32
```

#### none returns default

**Provisions**: `model.Name{"hydra.core.lib.optionals.match.eliminatesByVariant"}`

```
actual: (λn:int32. literals.printInt32 n)
  (optionals.match⟨int32⟩⟨int32⟩ none⟨int32⟩ 99:int32 (λx:int32. math.mul⟨int32⟩ x 2:int32))
expected: (λn:int32. literals.printInt32 n) 99:int32
```

### convertsGivenToSingletonNoneToEmpty

#### given value

**Provisions**: `model.Name{"hydra.core.lib.optionals.toList.convertsGivenToSingletonNoneToEmpty"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (optionals.toList⟨int32⟩ (given 42:int32))
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) [42:int32]
```

#### none

**Provisions**: `model.Name{"hydra.core.lib.optionals.toList.convertsGivenToSingletonNoneToEmpty"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) (optionals.toList⟨int32⟩ none⟨int32⟩)
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) []⟨int32⟩
```

### returnsContainedValueOrDefault

#### given returns value

**Provisions**: `model.Name{"hydra.core.lib.optionals.withDefault.returnsContainedValueOrDefault"}`

```
actual: (λn:int32. literals.printInt32 n) (optionals.withDefault⟨int32⟩ 0:int32 (given 7:int32))
expected: (λn:int32. literals.printInt32 n) 7:int32
```

#### none returns default

**Provisions**: `model.Name{"hydra.core.lib.optionals.withDefault.returnsContainedValueOrDefault"}`

```
actual: (λn:int32. literals.printInt32 n) (optionals.withDefault⟨int32⟩ 99:int32 none⟨int32⟩)
expected: (λn:int32. literals.printInt32 n) 99:int32
```
