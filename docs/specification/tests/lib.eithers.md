<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.eithers

Generated from the kernel test module `hydra.core.test.lib.eithers` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/eithers.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.lib.equality as equality
import hydra.core.lib.literals as literals
import hydra.core.lib.logic as logic
import hydra.core.lib.math as math
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.testing as testing
```

## hydra.core.lib.eithers primitives

### chainsOnRightShortCircuitsOnLeft

#### bind Right with success

**Provisions**: `model.Name{"hydra.core.lib.eithers.bind.chainsOnRightShortCircuitsOnLeft"}`

```
actual: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (eithers.bind⟨int32⟩⟨string⟩⟨int32⟩
    (right "ab")⟨int32⟩⟨string⟩
    (λs:string. logic.ifElse⟨either int32 int32⟩
        (strings.isEmpty s)
        (left 0:int32)⟨int32⟩⟨int32⟩
        (right (strings.length s))⟨int32⟩⟨int32⟩))
expected: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (right 2:int32)⟨int32⟩⟨int32⟩
```

#### bind Right with failure

**Provisions**: `model.Name{"hydra.core.lib.eithers.bind.chainsOnRightShortCircuitsOnLeft"}`

```
actual: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (eithers.bind⟨int32⟩⟨string⟩⟨int32⟩
    (right "")⟨int32⟩⟨string⟩
    (λs:string. logic.ifElse⟨either int32 int32⟩
        (strings.isEmpty s)
        (left 0:int32)⟨int32⟩⟨int32⟩
        (right (strings.length s))⟨int32⟩⟨int32⟩))
expected: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (left 0:int32)⟨int32⟩⟨int32⟩
```

#### bind Left returns Left unchanged

**Provisions**: `model.Name{"hydra.core.lib.eithers.bind.chainsOnRightShortCircuitsOnLeft"}`

```
actual: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (eithers.bind⟨int32⟩⟨string⟩⟨int32⟩
    (left 42:int32)⟨int32⟩⟨string⟩
    (λs:string. logic.ifElse⟨either int32 int32⟩
        (strings.isEmpty s)
        (left 0:int32)⟨int32⟩⟨int32⟩
        (right (strings.length s))⟨int32⟩⟨int32⟩))
expected: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (left 42:int32)⟨int32⟩⟨int32⟩
```

### mapsBothSidesIndependently

#### map left value

**Provisions**: `model.Name{"hydra.core.lib.eithers.bimap.mapsBothSidesIndependently"}`

```
actual: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (eithers.bimap⟨int32⟩⟨string⟩⟨int32⟩⟨int32⟩
    (λx:int32. math.mul⟨int32⟩ x 2:int32)
    (λs:string. strings.length s)
    (left 5:int32)⟨int32⟩⟨string⟩)
expected: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (left 10:int32)⟨int32⟩⟨int32⟩
```

#### map right value

**Provisions**: `model.Name{"hydra.core.lib.eithers.bimap.mapsBothSidesIndependently"}`

```
actual: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (eithers.bimap⟨int32⟩⟨string⟩⟨int32⟩⟨int32⟩
    (λx:int32. math.mul⟨int32⟩ x 2:int32)
    (λs:string. strings.length s)
    (right "ab")⟨int32⟩⟨string⟩)
expected: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (right 2:int32)⟨int32⟩⟨int32⟩
```

### testsLeftVariant

#### left value

**Provisions**: `model.Name{"hydra.core.lib.eithers.isLeft.testsLeftVariant"}`

```
actual: (λb:boolean. literals.printBoolean b) (eithers.isLeft⟨int32⟩⟨unit⟩ (left 42:int32)⟨int32⟩⟨unit⟩)
expected: (λb:boolean. literals.printBoolean b) true
```

#### right value

**Provisions**: `model.Name{"hydra.core.lib.eithers.isLeft.testsLeftVariant"}`

```
actual: (λb:boolean. literals.printBoolean b) (eithers.isLeft⟨unit⟩⟨string⟩ (right "test")⟨unit⟩⟨string⟩)
expected: (λb:boolean. literals.printBoolean b) false
```

### testsRightVariant

#### right value

**Provisions**: `model.Name{"hydra.core.lib.eithers.isRight.testsRightVariant"}`

```
actual: (λb:boolean. literals.printBoolean b) (eithers.isRight⟨unit⟩⟨string⟩ (right "test")⟨unit⟩⟨string⟩)
expected: (λb:boolean. literals.printBoolean b) true
```

#### left value

**Provisions**: `model.Name{"hydra.core.lib.eithers.isRight.testsRightVariant"}`

```
actual: (λb:boolean. literals.printBoolean b) (eithers.isRight⟨int32⟩⟨unit⟩ (left 42:int32)⟨int32⟩⟨unit⟩)
expected: (λb:boolean. literals.printBoolean b) false
```

### eliminatesByVariant

#### apply left function

**Provisions**: `model.Name{"hydra.core.lib.eithers.either.eliminatesByVariant"}`

```
actual: (λn:int32. literals.printInt32 n)
  (eithers.either⟨int32⟩⟨string⟩⟨int32⟩
    (λx:int32. math.mul⟨int32⟩ x 2:int32)
    (λs:string. strings.length s)
    (left 5:int32)⟨int32⟩⟨string⟩)
expected: (λn:int32. literals.printInt32 n) 10:int32
```

#### apply right function

**Provisions**: `model.Name{"hydra.core.lib.eithers.either.eliminatesByVariant"}`

```
actual: (λn:int32. literals.printInt32 n)
  (eithers.either⟨int32⟩⟨string⟩⟨int32⟩
    (λx:int32. math.mul⟨int32⟩ x 2:int32)
    (λs:string. strings.length s)
    (right "ab")⟨int32⟩⟨string⟩)
expected: (λn:int32. literals.printInt32 n) 2:int32
```

### foldsLeftShortCircuitingOnLeft

#### fold succeeds on all elements

**Provisions**: `model.Name{"hydra.core.lib.eithers.foldList.foldsLeftShortCircuitingOnLeft"}`

```
actual: (λe:either string int32. print.model.either⟨string⟩⟨int32⟩
    (λs:string. literals.printString s)
    (λn:int32. literals.printInt32 n)
    e)
  (eithers.foldList⟨int32⟩⟨int32⟩⟨string⟩
    (λacc:int32, el:int32. logic.ifElse⟨either string int32⟩
        (equality.equal⟨int32⟩ el 0:int32)
        (left "zero")⟨string⟩⟨int32⟩
        (right (math.add⟨int32⟩ acc el))⟨string⟩⟨int32⟩)
    0:int32
    [1:int32, 2:int32, 3:int32])
expected: (λe:either string int32. print.model.either⟨string⟩⟨int32⟩
    (λs:string. literals.printString s)
    (λn:int32. literals.printInt32 n)
    e)
  (right 6:int32)⟨string⟩⟨int32⟩
```

#### fold short-circuits on failure

**Provisions**: `model.Name{"hydra.core.lib.eithers.foldList.foldsLeftShortCircuitingOnLeft"}`

```
actual: (λe:either string int32. print.model.either⟨string⟩⟨int32⟩
    (λs:string. literals.printString s)
    (λn:int32. literals.printInt32 n)
    e)
  (eithers.foldList⟨int32⟩⟨int32⟩⟨string⟩
    (λacc:int32, el:int32. logic.ifElse⟨either string int32⟩
        (equality.equal⟨int32⟩ el 0:int32)
        (left "zero")⟨string⟩⟨int32⟩
        (right (math.add⟨int32⟩ acc el))⟨string⟩⟨int32⟩)
    0:int32
    [1:int32, 0:int32, 3:int32])
expected: (λe:either string int32. print.model.either⟨string⟩⟨int32⟩
    (λs:string. literals.printString s)
    (λn:int32. literals.printInt32 n)
    e)
  (left "zero")⟨string⟩⟨int32⟩
```

#### fold empty list

**Provisions**: `model.Name{"hydra.core.lib.eithers.foldList.foldsLeftShortCircuitingOnLeft"}`

```
actual: (λe:either string int32. print.model.either⟨string⟩⟨int32⟩
    (λs:string. literals.printString s)
    (λn:int32. literals.printInt32 n)
    e)
  (eithers.foldList⟨int32⟩⟨int32⟩⟨string⟩
    (λacc:int32, el:int32. logic.ifElse⟨either string int32⟩
        (equality.equal⟨int32⟩ el 0:int32)
        (left "zero")⟨string⟩⟨int32⟩
        (right (math.add⟨int32⟩ acc el))⟨string⟩⟨int32⟩)
    0:int32
    []⟨int32⟩)
expected: (λe:either string int32. print.model.either⟨string⟩⟨int32⟩
    (λs:string. literals.printString s)
    (λn:int32. literals.printInt32 n)
    e)
  (right 0:int32)⟨string⟩⟨int32⟩
```

### constructsLeftVariant

#### wrap a value as left

**Provisions**: `model.Name{"hydra.core.lib.eithers.left.constructsLeftVariant"}`

```
actual: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (eithers.left⟨int32⟩⟨int32⟩ 5:int32)
expected: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (left 5:int32)⟨int32⟩⟨int32⟩
```

### extractsLeftValuesPreservingOrder

#### filter left values

**Provisions**: `model.Name{"hydra.core.lib.eithers.lefts.extractsLeftValuesPreservingOrder"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (eithers.lefts⟨int32⟩⟨string⟩
    [(left 1:int32)⟨int32⟩⟨string⟩, (right "a")⟨int32⟩⟨string⟩, (left 2:int32)⟨int32⟩⟨string⟩, (right "b")⟨int32⟩⟨string⟩])
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) [1:int32, 2:int32]
```

#### all lefts

**Provisions**: `model.Name{"hydra.core.lib.eithers.lefts.extractsLeftValuesPreservingOrder"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (eithers.lefts⟨int32⟩⟨unit⟩ [(left 1:int32)⟨int32⟩⟨unit⟩, (left 2:int32)⟨int32⟩⟨unit⟩])
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) [1:int32, 2:int32]
```

#### all rights

**Provisions**: `model.Name{"hydra.core.lib.eithers.lefts.extractsLeftValuesPreservingOrder"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (eithers.lefts⟨int32⟩⟨string⟩ [(right "a")⟨int32⟩⟨string⟩, (right "b")⟨int32⟩⟨string⟩])
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) []⟨int32⟩
```

#### empty list

**Provisions**: `model.Name{"hydra.core.lib.eithers.lefts.extractsLeftValuesPreservingOrder"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (eithers.lefts⟨int32⟩⟨unit⟩ []⟨either int32 unit⟩)
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) []⟨int32⟩
```

### constructsRightVariant

#### wrap a value as right

**Provisions**: `model.Name{"hydra.core.lib.eithers.right.constructsRightVariant"}`

```
actual: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (eithers.right⟨int32⟩⟨int32⟩ 5:int32)
expected: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (right 5:int32)⟨int32⟩⟨int32⟩
```

### extractsRightValuesPreservingOrder

#### filter right values

**Provisions**: `model.Name{"hydra.core.lib.eithers.rights.extractsRightValuesPreservingOrder"}`

```
actual: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
  (eithers.rights⟨int32⟩⟨string⟩
    [(left 1:int32)⟨int32⟩⟨string⟩, (right "a")⟨int32⟩⟨string⟩, (left 2:int32)⟨int32⟩⟨string⟩, (right "b")⟨int32⟩⟨string⟩])
expected: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs) ["a", "b"]
```

#### all rights

**Provisions**: `model.Name{"hydra.core.lib.eithers.rights.extractsRightValuesPreservingOrder"}`

```
actual: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
  (eithers.rights⟨unit⟩⟨string⟩ [(right "a")⟨unit⟩⟨string⟩, (right "b")⟨unit⟩⟨string⟩])
expected: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs) ["a", "b"]
```

#### all lefts

**Provisions**: `model.Name{"hydra.core.lib.eithers.rights.extractsRightValuesPreservingOrder"}`

```
actual: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
  (eithers.rights⟨int32⟩⟨string⟩ [(left 1:int32)⟨int32⟩⟨string⟩, (left 2:int32)⟨int32⟩⟨string⟩])
expected: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs) []⟨string⟩
```

#### empty list

**Provisions**: `model.Name{"hydra.core.lib.eithers.rights.extractsRightValuesPreservingOrder"}`

```
actual: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
  (eithers.rights⟨unit⟩⟨string⟩ []⟨either unit string⟩)
expected: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs) []⟨string⟩
```

### splitsIntoLeftsAndRights

#### partition mixed

**Provisions**: `model.Name{"hydra.core.lib.eithers.partition.splitsIntoLeftsAndRights"}`

```
actual: (λp:(list int32, list string). print.model.pair⟨list int32⟩⟨list string⟩
    (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
    (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
    p)
  (eithers.partition⟨int32⟩⟨string⟩
    [(left 1:int32)⟨int32⟩⟨string⟩, (right "a")⟨int32⟩⟨string⟩, (left 2:int32)⟨int32⟩⟨string⟩, (right "b")⟨int32⟩⟨string⟩])
expected: (λp:(list int32, list string). print.model.pair⟨list int32⟩⟨list string⟩
    (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
    (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
    p)
  ([1:int32, 2:int32], ["a", "b"])⟨list int32⟩⟨list string⟩
```

#### all lefts

**Provisions**: `model.Name{"hydra.core.lib.eithers.partition.splitsIntoLeftsAndRights"}`

```
actual: (λp:(list int32, list string). print.model.pair⟨list int32⟩⟨list string⟩
    (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
    (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
    p)
  (eithers.partition⟨int32⟩⟨string⟩ [(left 1:int32)⟨int32⟩⟨string⟩, (left 2:int32)⟨int32⟩⟨string⟩])
expected: (λp:(list int32, list string). print.model.pair⟨list int32⟩⟨list string⟩
    (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
    (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
    p)
  ([1:int32, 2:int32], []⟨string⟩)⟨list int32⟩⟨list string⟩
```

#### all rights

**Provisions**: `model.Name{"hydra.core.lib.eithers.partition.splitsIntoLeftsAndRights"}`

```
actual: (λp:(list int32, list string). print.model.pair⟨list int32⟩⟨list string⟩
    (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
    (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
    p)
  (eithers.partition⟨int32⟩⟨string⟩ [(right "a")⟨int32⟩⟨string⟩, (right "b")⟨int32⟩⟨string⟩])
expected: (λp:(list int32, list string). print.model.pair⟨list int32⟩⟨list string⟩
    (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
    (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
    p)
  ([]⟨int32⟩, ["a", "b"])⟨list int32⟩⟨list string⟩
```

#### empty list

**Provisions**: `model.Name{"hydra.core.lib.eithers.partition.splitsIntoLeftsAndRights"}`

```
actual: (λp:(list int32, list string). print.model.pair⟨list int32⟩⟨list string⟩
    (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
    (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
    p)
  (eithers.partition⟨int32⟩⟨string⟩ []⟨either int32 string⟩)
expected: (λp:(list int32, list string). print.model.pair⟨list int32⟩⟨list string⟩
    (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
    (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
    p)
  ([]⟨int32⟩, []⟨string⟩)⟨list int32⟩⟨list string⟩
```

### mapsRightPreservesLeft

#### map right value

**Provisions**: `model.Name{"hydra.core.lib.eithers.map.mapsRightPreservesLeft"}`

```
actual: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (eithers.map⟨int32⟩⟨int32⟩⟨int32⟩ (λx:int32. math.mul⟨int32⟩ x 2:int32) (right 5:int32)⟨int32⟩⟨int32⟩)
expected: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (right 10:int32)⟨int32⟩⟨int32⟩
```

#### preserve left

**Provisions**: `model.Name{"hydra.core.lib.eithers.map.mapsRightPreservesLeft"}`

```
actual: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (eithers.map⟨int32⟩⟨int32⟩⟨int32⟩ (λx:int32. math.mul⟨int32⟩ x 2:int32) (left 99:int32)⟨int32⟩⟨int32⟩)
expected: (λe:either int32 int32. print.model.either⟨int32⟩⟨int32⟩
    (λn:int32. literals.printInt32 n)
    (λn:int32. literals.printInt32 n)
    e)
  (left 99:int32)⟨int32⟩⟨int32⟩
```

### traversesCollectingOrShortCircuiting

#### all succeed

**Provisions**: `model.Name{"hydra.core.lib.eithers.mapList.traversesCollectingOrShortCircuiting"}`

```
actual: (λe:either string (list int32). print.model.either⟨string⟩⟨list int32⟩
    (λs:string. literals.printString s)
    (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
    e)
  (eithers.mapList⟨int32⟩⟨int32⟩⟨string⟩
    (λx:int32. logic.ifElse⟨either string int32⟩
        (equality.equal⟨int32⟩ x 0:int32)
        (left "zero")⟨string⟩⟨int32⟩
        (right (math.mul⟨int32⟩ x 2:int32))⟨string⟩⟨int32⟩)
    [1:int32, 2:int32, 3:int32])
expected: (λe:either string (list int32). print.model.either⟨string⟩⟨list int32⟩
    (λs:string. literals.printString s)
    (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
    e)
  (right [2:int32, 4:int32, 6:int32])⟨string⟩⟨list int32⟩
```

#### first fails

**Provisions**: `model.Name{"hydra.core.lib.eithers.mapList.traversesCollectingOrShortCircuiting"}`

```
actual: (λe:either string (list int32). print.model.either⟨string⟩⟨list int32⟩
    (λs:string. literals.printString s)
    (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
    e)
  (eithers.mapList⟨int32⟩⟨int32⟩⟨string⟩
    (λx:int32. logic.ifElse⟨either string int32⟩
        (equality.equal⟨int32⟩ x 0:int32)
        (left "zero")⟨string⟩⟨int32⟩
        (right (math.mul⟨int32⟩ x 2:int32))⟨string⟩⟨int32⟩)
    [1:int32, 0:int32, 3:int32])
expected: (λe:either string (list int32). print.model.either⟨string⟩⟨list int32⟩
    (λs:string. literals.printString s)
    (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
    e)
  (left "zero")⟨string⟩⟨list int32⟩
```

#### empty list

**Provisions**: `model.Name{"hydra.core.lib.eithers.mapList.traversesCollectingOrShortCircuiting"}`

```
actual: (λe:either string (list int32). print.model.either⟨string⟩⟨list int32⟩
    (λs:string. literals.printString s)
    (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
    e)
  (eithers.mapList⟨int32⟩⟨int32⟩⟨string⟩
    (λx:int32. logic.ifElse⟨either string int32⟩
        (equality.equal⟨int32⟩ x 0:int32)
        (left "zero")⟨string⟩⟨int32⟩
        (right (math.mul⟨int32⟩ x 2:int32))⟨string⟩⟨int32⟩)
    []⟨int32⟩)
expected: (λe:either string (list int32). print.model.either⟨string⟩⟨list int32⟩
    (λs:string. literals.printString s)
    (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
    e)
  (right ([]⟨int32⟩))⟨string⟩⟨list int32⟩
```

### traversesOptionalCollectingOrShortCircuiting

#### given succeeds

**Provisions**: `model.Name{"hydra.core.lib.eithers.mapOptional.traversesOptionalCollectingOrShortCircuiting"}`

```
actual: (λe:either string (optional int32). print.model.either⟨string⟩⟨optional int32⟩
    (λs:string. literals.printString s)
    (λmx:optional int32. print.model.optional⟨int32⟩
        (λn:int32. literals.printInt32 n)
        mx)
    e)
  (eithers.mapOptional⟨int32⟩⟨int32⟩⟨string⟩
    (λx:int32. logic.ifElse⟨either string int32⟩
        (equality.equal⟨int32⟩ x 0:int32)
        (left "zero")⟨string⟩⟨int32⟩
        (right (math.mul⟨int32⟩ x 2:int32))⟨string⟩⟨int32⟩)
    (given 5:int32))
expected: (λe:either string (optional int32). print.model.either⟨string⟩⟨optional int32⟩
    (λs:string. literals.printString s)
    (λmx:optional int32. print.model.optional⟨int32⟩
        (λn:int32. literals.printInt32 n)
        mx)
    e)
  (right (given 10:int32))⟨string⟩⟨optional int32⟩
```

#### given fails

**Provisions**: `model.Name{"hydra.core.lib.eithers.mapOptional.traversesOptionalCollectingOrShortCircuiting"}`

```
actual: (λe:either string (optional int32). print.model.either⟨string⟩⟨optional int32⟩
    (λs:string. literals.printString s)
    (λmx:optional int32. print.model.optional⟨int32⟩
        (λn:int32. literals.printInt32 n)
        mx)
    e)
  (eithers.mapOptional⟨int32⟩⟨int32⟩⟨string⟩
    (λx:int32. logic.ifElse⟨either string int32⟩
        (equality.equal⟨int32⟩ x 0:int32)
        (left "zero")⟨string⟩⟨int32⟩
        (right (math.mul⟨int32⟩ x 2:int32))⟨string⟩⟨int32⟩)
    (given 0:int32))
expected: (λe:either string (optional int32). print.model.either⟨string⟩⟨optional int32⟩
    (λs:string. literals.printString s)
    (λmx:optional int32. print.model.optional⟨int32⟩
        (λn:int32. literals.printInt32 n)
        mx)
    e)
  (left "zero")⟨string⟩⟨optional int32⟩
```

#### none

**Provisions**: `model.Name{"hydra.core.lib.eithers.mapOptional.traversesOptionalCollectingOrShortCircuiting"}`

```
actual: (λe:either string (optional int32). print.model.either⟨string⟩⟨optional int32⟩
    (λs:string. literals.printString s)
    (λmx:optional int32. print.model.optional⟨int32⟩
        (λn:int32. literals.printInt32 n)
        mx)
    e)
  (eithers.mapOptional⟨int32⟩⟨int32⟩⟨string⟩
    (λx:int32. logic.ifElse⟨either string int32⟩
        (equality.equal⟨int32⟩ x 0:int32)
        (left "zero")⟨string⟩⟨int32⟩
        (right (math.mul⟨int32⟩ x 2:int32))⟨string⟩⟨int32⟩)
    none⟨int32⟩)
expected: (λe:either string (optional int32). print.model.either⟨string⟩⟨optional int32⟩
    (λs:string. literals.printString s)
    (λmx:optional int32. print.model.optional⟨int32⟩
        (λn:int32. literals.printInt32 n)
        mx)
    e)
  (right (none⟨int32⟩))⟨string⟩⟨optional int32⟩
```

### traversesSetCollectingOrShortCircuiting

#### all succeed

**Provisions**: `model.Name{"hydra.core.lib.eithers.mapSet.traversesSetCollectingOrShortCircuiting"}`

```
actual: (λe:either int32 (set int32). print.model.either⟨int32⟩⟨set int32⟩
    (λn:int32. literals.printInt32 n)
    (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
    e)
  (eithers.mapSet⟨int32⟩⟨int32⟩⟨int32⟩
    (λx:int32. logic.ifElse⟨either int32 int32⟩
        (equality.equal⟨int32⟩ x 0:int32)
        (left -1:int32)⟨int32⟩⟨int32⟩
        (right (math.mul⟨int32⟩ x 2:int32))⟨int32⟩⟨int32⟩)
    set{1:int32, 2:int32, 3:int32})
expected: (λe:either int32 (set int32). print.model.either⟨int32⟩⟨set int32⟩
    (λn:int32. literals.printInt32 n)
    (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
    e)
  (right set{2:int32, 4:int32, 6:int32})⟨int32⟩⟨set int32⟩
```

#### one fails

**Provisions**: `model.Name{"hydra.core.lib.eithers.mapSet.traversesSetCollectingOrShortCircuiting"}`

```
actual: (λe:either int32 (set int32). print.model.either⟨int32⟩⟨set int32⟩
    (λn:int32. literals.printInt32 n)
    (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
    e)
  (eithers.mapSet⟨int32⟩⟨int32⟩⟨int32⟩
    (λx:int32. logic.ifElse⟨either int32 int32⟩
        (equality.equal⟨int32⟩ x 0:int32)
        (left -1:int32)⟨int32⟩⟨int32⟩
        (right (math.mul⟨int32⟩ x 2:int32))⟨int32⟩⟨int32⟩)
    set{0:int32, 1:int32, 3:int32})
expected: (λe:either int32 (set int32). print.model.either⟨int32⟩⟨set int32⟩
    (λn:int32. literals.printInt32 n)
    (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
    e)
  (left -1:int32)⟨int32⟩⟨set int32⟩
```

#### empty set

**Provisions**: `model.Name{"hydra.core.lib.eithers.mapSet.traversesSetCollectingOrShortCircuiting"}`

```
actual: (λe:either int32 (set int32). print.model.either⟨int32⟩⟨set int32⟩
    (λn:int32. literals.printInt32 n)
    (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
    e)
  (eithers.mapSet⟨int32⟩⟨int32⟩⟨int32⟩
    (λx:int32. logic.ifElse⟨either int32 int32⟩
        (equality.equal⟨int32⟩ x 0:int32)
        (left -1:int32)⟨int32⟩⟨int32⟩
        (right (math.mul⟨int32⟩ x 2:int32))⟨int32⟩⟨int32⟩)
    set{}⟨int32⟩)
expected: (λe:either int32 (set int32). print.model.either⟨int32⟩⟨set int32⟩
    (λn:int32. literals.printInt32 n)
    (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
    e)
  (right (set{}⟨int32⟩))⟨int32⟩⟨set int32⟩
```
