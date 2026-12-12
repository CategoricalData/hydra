<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.pairs

Generated from the kernel test module `hydra.core.test.lib.pairs` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/pairs.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.literals as literals
import hydra.core.lib.math as math
import hydra.core.lib.pairs as pairs
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.testing as testing
```

## hydra.core.lib.pairs primitives

### mapsBothElementsIndependently

#### transform both elements

**Provisions**: `model.Name{"hydra.core.lib.pairs.bimap.mapsBothElementsIndependently"}`

```
actual: (λp:(int32, int32). strings.concat
    ["(", literals.printInt32 (pairs.first⟨int32⟩⟨int32⟩ p), ", ", literals.printInt32 (pairs.second⟨int32⟩⟨int32⟩ p), ")"])
  (pairs.bimap⟨int32⟩⟨string⟩⟨int32⟩⟨int32⟩
    (λx:int32. math.mul⟨int32⟩ x 2:int32)
    (λs:string. strings.length s)
    (5:int32, "ab")⟨int32⟩⟨string⟩)
expected: (λp:(int32, int32). strings.concat
    ["(", literals.printInt32 (pairs.first⟨int32⟩⟨int32⟩ p), ", ", literals.printInt32 (pairs.second⟨int32⟩⟨int32⟩ p), ")"])
  (10:int32, 2:int32)⟨int32⟩⟨int32⟩
```

#### with zero

**Provisions**: `model.Name{"hydra.core.lib.pairs.bimap.mapsBothElementsIndependently"}`

```
actual: (λp:(int32, int32). strings.concat
    ["(", literals.printInt32 (pairs.first⟨int32⟩⟨int32⟩ p), ", ", literals.printInt32 (pairs.second⟨int32⟩⟨int32⟩ p), ")"])
  (pairs.bimap⟨int32⟩⟨string⟩⟨int32⟩⟨int32⟩
    (λx:int32. math.mul⟨int32⟩ x 2:int32)
    (λs:string. strings.length s)
    (0:int32, "hello")⟨int32⟩⟨string⟩)
expected: (λp:(int32, int32). strings.concat
    ["(", literals.printInt32 (pairs.first⟨int32⟩⟨int32⟩ p), ", ", literals.printInt32 (pairs.second⟨int32⟩⟨int32⟩ p), ")"])
  (0:int32, 5:int32)⟨int32⟩⟨int32⟩
```

### returnsFirstComponent

#### extract first element

**Provisions**: `model.Name{"hydra.core.lib.pairs.first.returnsFirstComponent"}`

```
actual: (λn:int32. literals.printInt32 n) (pairs.first⟨int32⟩⟨string⟩ (42:int32, "hello")⟨int32⟩⟨string⟩)
expected: (λn:int32. literals.printInt32 n) 42:int32
```

#### with zero

**Provisions**: `model.Name{"hydra.core.lib.pairs.first.returnsFirstComponent"}`

```
actual: (λn:int32. literals.printInt32 n) (pairs.first⟨int32⟩⟨string⟩ (0:int32, "world")⟨int32⟩⟨string⟩)
expected: (λn:int32. literals.printInt32 n) 0:int32
```

#### negative number

**Provisions**: `model.Name{"hydra.core.lib.pairs.first.returnsFirstComponent"}`

```
actual: (λn:int32. literals.printInt32 n) (pairs.first⟨int32⟩⟨string⟩ (-5:int32, "test")⟨int32⟩⟨string⟩)
expected: (λn:int32. literals.printInt32 n) -5:int32
```

### constructsFromTwoValues

#### construct a pair

**Provisions**: `model.Name{"hydra.core.lib.pairs.pair.constructsFromTwoValues"}`

```
actual: (λp:(int32, string). strings.concat
    ["(", literals.printInt32 (pairs.first⟨int32⟩⟨string⟩ p), ", ", pairs.second⟨int32⟩⟨string⟩ p, ")"])
  (pairs.pair⟨int32⟩⟨string⟩ 42:int32 "hello")
expected: (λp:(int32, string). strings.concat
    ["(", literals.printInt32 (pairs.first⟨int32⟩⟨string⟩ p), ", ", pairs.second⟨int32⟩⟨string⟩ p, ")"])
  (42:int32, "hello")⟨int32⟩⟨string⟩
```

#### with zero

**Provisions**: `model.Name{"hydra.core.lib.pairs.pair.constructsFromTwoValues"}`

```
actual: (λp:(int32, string). strings.concat
    ["(", literals.printInt32 (pairs.first⟨int32⟩⟨string⟩ p), ", ", pairs.second⟨int32⟩⟨string⟩ p, ")"])
  (pairs.pair⟨int32⟩⟨string⟩ 0:int32 "world")
expected: (λp:(int32, string). strings.concat
    ["(", literals.printInt32 (pairs.first⟨int32⟩⟨string⟩ p), ", ", pairs.second⟨int32⟩⟨string⟩ p, ")"])
  (0:int32, "world")⟨int32⟩⟨string⟩
```

#### negative number

**Provisions**: `model.Name{"hydra.core.lib.pairs.pair.constructsFromTwoValues"}`

```
actual: (λp:(int32, string). strings.concat
    ["(", literals.printInt32 (pairs.first⟨int32⟩⟨string⟩ p), ", ", pairs.second⟨int32⟩⟨string⟩ p, ")"])
  (pairs.pair⟨int32⟩⟨string⟩ -5:int32 "test")
expected: (λp:(int32, string). strings.concat
    ["(", literals.printInt32 (pairs.first⟨int32⟩⟨string⟩ p), ", ", pairs.second⟨int32⟩⟨string⟩ p, ")"])
  (-5:int32, "test")⟨int32⟩⟨string⟩
```

### returnsSecondComponent

#### extract second element

**Provisions**: `model.Name{"hydra.core.lib.pairs.second.returnsSecondComponent"}`

```
actual: (λs:string. s) (pairs.second⟨int32⟩⟨string⟩ (42:int32, "hello")⟨int32⟩⟨string⟩)
expected: (λs:string. s) "hello"
```

#### empty string

**Provisions**: `model.Name{"hydra.core.lib.pairs.second.returnsSecondComponent"}`

```
actual: (λs:string. s) (pairs.second⟨int32⟩⟨string⟩ (0:int32, "")⟨int32⟩⟨string⟩)
expected: (λs:string. s) ""
```

#### long string

**Provisions**: `model.Name{"hydra.core.lib.pairs.second.returnsSecondComponent"}`

```
actual: (λs:string. s) (pairs.second⟨int32⟩⟨string⟩ (123:int32, "testing")⟨int32⟩⟨string⟩)
expected: (λs:string. s) "testing"
```
