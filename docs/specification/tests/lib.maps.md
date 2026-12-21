<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.maps

Generated from the kernel test module `hydra.core.test.lib.maps` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/maps.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.chars as chars
import hydra.core.lib.equality as equality
import hydra.core.lib.literals as literals
import hydra.core.lib.maps as maps
import hydra.core.lib.math as math
import hydra.core.lib.optionals as optionals
import hydra.core.lib.ordering as ordering
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.testing as testing
```

## hydra.core.lib.maps primitives

### insertsUpdatesOrDeletes

#### insert new key

**Provisions**: `model.Name{"hydra.core.lib.maps.alter.insertsUpdatesOrDeletes"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.alter⟨string⟩⟨int32⟩ (λ_:optional string. given "new") 3:int32 map{1:int32 = "a", 2:int32 = "b"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a", 2:int32 = "b", 3:int32 = "new"}
```

#### update existing key

**Provisions**: `model.Name{"hydra.core.lib.maps.alter.insertsUpdatesOrDeletes"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.alter⟨string⟩⟨int32⟩ (λ_:optional string. given "updated") 2:int32 map{1:int32 = "a", 2:int32 = "b"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a", 2:int32 = "updated"}
```

#### delete key

**Provisions**: `model.Name{"hydra.core.lib.maps.alter.insertsUpdatesOrDeletes"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.alter⟨string⟩⟨int32⟩ (λ_:optional string. none⟨string⟩) 2:int32 map{1:int32 = "a", 2:int32 = "b"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a"}
```

### bimap

#### transformsKeysAndValues

##### transform both

**Provisions**: `model.Name{"hydra.core.lib.maps.bimap.transformsKeysAndValues"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.bimap⟨int32⟩⟨int32⟩⟨string⟩⟨string⟩
    (λk:int32. math.mul⟨int32⟩ k 2:int32)
    (λv:string. strings.toUpper v)
    map{1:int32 = "a", 2:int32 = "b"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{2:int32 = "A", 4:int32 = "B"}
```

#### emptyInput

##### empty map

**Provisions**: `model.Name{"hydra.core.lib.maps.bimap.emptyInput"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.bimap⟨int32⟩⟨int32⟩⟨string⟩⟨string⟩
    (λk:int32. math.mul⟨int32⟩ k 2:int32)
    (λv:string. strings.toUpper v)
    map{}⟨int32⟩⟨string⟩)
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{}⟨int32⟩⟨string⟩
```

### difference

#### removesBindingsWithKeysInSecondMap

##### remove bindings

**Provisions**: `model.Name{"hydra.core.lib.maps.difference.removesBindingsWithKeysInSecondMap"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.difference⟨int32⟩⟨string⟩ map{1:int32 = "a", 2:int32 = "b", 3:int32 = "c"} map{2:int32 = "x", 4:int32 = "y"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a", 3:int32 = "c"}
```

##### no overlap

**Provisions**: `model.Name{"hydra.core.lib.maps.difference.removesBindingsWithKeysInSecondMap"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.difference⟨int32⟩⟨string⟩ map{1:int32 = "a", 2:int32 = "b"} map{3:int32 = "x", 4:int32 = "y"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a", 2:int32 = "b"}
```

#### identityWhenSecondEmpty

##### difference with empty

**Provisions**: `model.Name{"hydra.core.lib.maps.difference.identityWhenSecondEmpty"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.difference⟨int32⟩⟨string⟩ map{1:int32 = "a", 2:int32 = "b"} map{}⟨int32⟩⟨string⟩)
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a", 2:int32 = "b"}
```

### elems

#### returnsValuesInKeyOrder

##### get all elements

**Provisions**: `model.Name{"hydra.core.lib.maps.elems.returnsValuesInKeyOrder"}`

```
actual: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
  (maps.elems⟨int32⟩⟨string⟩ map{1:int32 = "a", 2:int32 = "b"})
expected: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs) ["a", "b"]
```

##### unsorted keys

**Provisions**: `model.Name{"hydra.core.lib.maps.elems.returnsValuesInKeyOrder"}`

```
actual: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
  (maps.elems⟨int32⟩⟨string⟩ map{1:int32 = "a", 2:int32 = "b", 3:int32 = "c"})
expected: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs) ["a", "b", "c"]
```

#### emptyInput

##### empty map

**Provisions**: `model.Name{"hydra.core.lib.maps.elems.emptyInput"}`

```
actual: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
  (maps.elems⟨unit⟩⟨string⟩ map{}⟨unit⟩⟨string⟩)
expected: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs) []⟨string⟩
```

### hasNoBindings

#### empty map

**Provisions**: `model.Name{"hydra.core.lib.maps.empty.hasNoBindings"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  maps.empty⟨int32⟩⟨string⟩
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{}⟨int32⟩⟨string⟩
```

### filter

#### keepsMatchingValues

##### filter values starting with a

**Provisions**: `model.Name{"hydra.core.lib.maps.filter.keepsMatchingValues"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.filter⟨string⟩⟨int32⟩
    (λv:string. equality.equal⟨int32⟩
        (optionals.withDefault⟨int32⟩
          0:int32
          (optionals.map⟨int32⟩⟨int32⟩ (λc:int32. chars.toLower c) (strings.charAt 0:int32 v)))
        97:int32)
    map{1:int32 = "a", 2:int32 = "b", 3:int32 = "ab"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a", 3:int32 = "ab"}
```

#### boundaryCases

##### filter all

**Provisions**: `model.Name{"hydra.core.lib.maps.filter.boundaryCases"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.filter⟨string⟩⟨int32⟩
    (λv:string. equality.equal⟨int32⟩
        (optionals.withDefault⟨int32⟩
          0:int32
          (optionals.map⟨int32⟩⟨int32⟩ (λc:int32. chars.toLower c) (strings.charAt 0:int32 v)))
        97:int32)
    map{1:int32 = "b", 2:int32 = "c"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{}⟨int32⟩⟨string⟩
```

##### empty map

**Provisions**: `model.Name{"hydra.core.lib.maps.filter.boundaryCases"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.filter⟨string⟩⟨int32⟩
    (λv:string. equality.equal⟨int32⟩
        (optionals.withDefault⟨int32⟩
          0:int32
          (optionals.map⟨int32⟩⟨int32⟩ (λc:int32. chars.toLower c) (strings.charAt 0:int32 v)))
        97:int32)
    map{}⟨int32⟩⟨string⟩)
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{}⟨int32⟩⟨string⟩
```

### filterWithKey

#### keepsMatchingBindings

##### filter by key > 1

**Provisions**: `model.Name{"hydra.core.lib.maps.filterWithKey.keepsMatchingBindings"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.filterWithKey⟨int32⟩⟨string⟩
    (λk:int32, v:string. ordering.gt⟨int32⟩ k 1:int32)
    map{1:int32 = "a", 2:int32 = "b", 3:int32 = "c"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{2:int32 = "b", 3:int32 = "c"}
```

#### boundaryCases

##### filter all

**Provisions**: `model.Name{"hydra.core.lib.maps.filterWithKey.boundaryCases"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.filterWithKey⟨int32⟩⟨string⟩ (λk:int32, v:string. ordering.gt⟨int32⟩ k 1:int32) map{1:int32 = "a"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{}⟨int32⟩⟨string⟩
```

##### empty map

**Provisions**: `model.Name{"hydra.core.lib.maps.filterWithKey.boundaryCases"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.filterWithKey⟨int32⟩⟨string⟩ (λk:int32, v:string. ordering.gt⟨int32⟩ k 1:int32) map{}⟨int32⟩⟨string⟩)
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{}⟨int32⟩⟨string⟩
```

### returnsBoundValueOrDefault

#### find existing

**Provisions**: `model.Name{"hydra.core.lib.maps.findWithDefault.returnsBoundValueOrDefault"}`

```
actual: (λs:string. s) (maps.findWithDefault⟨string⟩⟨int32⟩ "default" 2:int32 map{1:int32 = "a", 2:int32 = "b"})
expected: (λs:string. s) "b"
```

#### use default

**Provisions**: `model.Name{"hydra.core.lib.maps.findWithDefault.returnsBoundValueOrDefault"}`

```
actual: (λs:string. s) (maps.findWithDefault⟨string⟩⟨int32⟩ "default" 3:int32 map{1:int32 = "a", 2:int32 = "b"})
expected: (λs:string. s) "default"
```

### fromList

#### buildsMapFromPairs

##### create from pairs

**Provisions**: `model.Name{"hydra.core.lib.maps.fromList.buildsMapFromPairs"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.fromList⟨int32⟩⟨string⟩ [(1:int32, "a")⟨int32⟩⟨string⟩, (2:int32, "b")⟨int32⟩⟨string⟩])
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a", 2:int32 = "b"}
```

#### lastDuplicateWins

##### duplicate keys

**Provisions**: `model.Name{"hydra.core.lib.maps.fromList.lastDuplicateWins"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.fromList⟨int32⟩⟨string⟩ [(1:int32, "a")⟨int32⟩⟨string⟩, (1:int32, "b")⟨int32⟩⟨string⟩])
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "b"}
```

#### emptyInput

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.maps.fromList.emptyInput"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.fromList⟨int32⟩⟨string⟩ []⟨(int32, string)⟩)
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{}⟨int32⟩⟨string⟩
```

### addsOrOverwritesBinding

#### insert new key

**Provisions**: `model.Name{"hydra.core.lib.maps.insert.addsOrOverwritesBinding"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.insert⟨int32⟩⟨string⟩ 3:int32 "c" map{1:int32 = "a", 2:int32 = "b"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a", 2:int32 = "b", 3:int32 = "c"}
```

#### update existing

**Provisions**: `model.Name{"hydra.core.lib.maps.insert.addsOrOverwritesBinding"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.insert⟨int32⟩⟨string⟩ 2:int32 "updated" map{1:int32 = "a", 2:int32 = "b"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a", 2:int32 = "updated"}
```

#### insert into empty

**Provisions**: `model.Name{"hydra.core.lib.maps.insert.addsOrOverwritesBinding"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.insert⟨int32⟩⟨string⟩ 1:int32 "x" map{}⟨int32⟩⟨string⟩)
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "x"}
```

### intersection

#### keepsBindingsWithKeysInBoth

##### common keys

**Provisions**: `model.Name{"hydra.core.lib.maps.intersection.keepsBindingsWithKeysInBoth"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.intersection⟨int32⟩⟨string⟩
    map{1:int32 = "a", 2:int32 = "b", 3:int32 = "c"}
    map{2:int32 = "x", 3:int32 = "y", 4:int32 = "z"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{2:int32 = "b", 3:int32 = "c"}
```

#### emptyWhenNoOverlapOrEitherEmpty

##### no common keys

**Provisions**: `model.Name{"hydra.core.lib.maps.intersection.emptyWhenNoOverlapOrEitherEmpty"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.intersection⟨int32⟩⟨string⟩ map{1:int32 = "a", 2:int32 = "b"} map{3:int32 = "x", 4:int32 = "y"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{}⟨int32⟩⟨string⟩
```

##### intersection with empty

**Provisions**: `model.Name{"hydra.core.lib.maps.intersection.emptyWhenNoOverlapOrEitherEmpty"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.intersection⟨int32⟩⟨string⟩ map{1:int32 = "a", 2:int32 = "b"} map{}⟨int32⟩⟨string⟩)
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{}⟨int32⟩⟨string⟩
```

### keys

#### returnsKeysInOrder

##### get all keys

**Provisions**: `model.Name{"hydra.core.lib.maps.keys.returnsKeysInOrder"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (maps.keys⟨int32⟩⟨string⟩ map{1:int32 = "a", 2:int32 = "b", 3:int32 = "c"})
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) [1:int32, 2:int32, 3:int32]
```

##### unsorted keys

**Provisions**: `model.Name{"hydra.core.lib.maps.keys.returnsKeysInOrder"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (maps.keys⟨int32⟩⟨string⟩ map{1:int32 = "a", 2:int32 = "b", 3:int32 = "c"})
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) [1:int32, 2:int32, 3:int32]
```

##### astral key after BMP key (code point)

**Provisions**: `model.Name{"hydra.core.lib.maps.keys.returnsKeysInOrder"}`

```
actual: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
  (maps.keys⟨string⟩⟨int32⟩ map{"～" = 2:int32, "😀" = 1:int32})
expected: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs) ["～", "😀"]
```

##### U+10000 key after U+E000 key (code point)

**Provisions**: `model.Name{"hydra.core.lib.maps.keys.returnsKeysInOrder"}`

```
actual: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
  (maps.keys⟨string⟩⟨int32⟩ map{"" = 2:int32, "𐀀" = 1:int32})
expected: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs) ["", "𐀀"]
```

#### emptyInput

##### empty map

**Provisions**: `model.Name{"hydra.core.lib.maps.keys.emptyInput"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (maps.keys⟨int32⟩⟨unit⟩ map{}⟨int32⟩⟨unit⟩)
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) []⟨int32⟩
```

### lookup

#### returnsBoundValue

##### find existing key

**Provisions**: `model.Name{"hydra.core.lib.maps.lookup.returnsBoundValue"}`

```
actual: (λmx:optional string. print.model.optional⟨string⟩ (λs:string. literals.printString s) mx)
  (maps.lookup⟨int32⟩⟨string⟩ 2:int32 map{1:int32 = "a", 2:int32 = "b"})
expected: (λmx:optional string. print.model.optional⟨string⟩ (λs:string. literals.printString s) mx) (given "b")
```

#### noneWhenAbsentOrEmpty

##### key not found

**Provisions**: `model.Name{"hydra.core.lib.maps.lookup.noneWhenAbsentOrEmpty"}`

```
actual: (λmx:optional string. print.model.optional⟨string⟩ (λs:string. literals.printString s) mx)
  (maps.lookup⟨int32⟩⟨string⟩ 3:int32 map{1:int32 = "a", 2:int32 = "b"})
expected: (λmx:optional string. print.model.optional⟨string⟩ (λs:string. literals.printString s) mx) none⟨string⟩
```

##### lookup in empty

**Provisions**: `model.Name{"hydra.core.lib.maps.lookup.noneWhenAbsentOrEmpty"}`

```
actual: (λmx:optional string. print.model.optional⟨string⟩ (λs:string. literals.printString s) mx)
  (maps.lookup⟨int32⟩⟨string⟩ 1:int32 map{}⟨int32⟩⟨string⟩)
expected: (λmx:optional string. print.model.optional⟨string⟩ (λs:string. literals.printString s) mx) none⟨string⟩
```

### map

#### appliesFunctionToValues

##### map over values

**Provisions**: `model.Name{"hydra.core.lib.maps.map.appliesFunctionToValues"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.map⟨string⟩⟨string⟩⟨int32⟩ (λs:string. strings.toUpper s) map{1:int32 = "a", 2:int32 = "b"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "A", 2:int32 = "B"}
```

#### emptyInput

##### map empty

**Provisions**: `model.Name{"hydra.core.lib.maps.map.emptyInput"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.map⟨string⟩⟨string⟩⟨int32⟩ (λs:string. strings.toUpper s) map{}⟨int32⟩⟨string⟩)
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{}⟨int32⟩⟨string⟩
```

### mapKeys

#### appliesFunctionToKeys

##### double keys

**Provisions**: `model.Name{"hydra.core.lib.maps.mapKeys.appliesFunctionToKeys"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.mapKeys⟨int32⟩⟨int32⟩⟨string⟩ (λk:int32. math.mul⟨int32⟩ k 2:int32) map{1:int32 = "a", 2:int32 = "b"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{2:int32 = "a", 4:int32 = "b"}
```

#### emptyInput

##### empty map

**Provisions**: `model.Name{"hydra.core.lib.maps.mapKeys.emptyInput"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.mapKeys⟨int32⟩⟨int32⟩⟨string⟩ (λk:int32. math.mul⟨int32⟩ k 2:int32) map{}⟨int32⟩⟨string⟩)
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{}⟨int32⟩⟨string⟩
```

### member

#### testsKeyPresence

##### key exists

**Provisions**: `model.Name{"hydra.core.lib.maps.member.testsKeyPresence"}`

```
actual: (λb:boolean. literals.printBoolean b) (maps.member⟨int32⟩⟨string⟩ 2:int32 map{1:int32 = "a", 2:int32 = "b"})
expected: (λb:boolean. literals.printBoolean b) true
```

#### falseWhenAbsentOrEmpty

##### key missing

**Provisions**: `model.Name{"hydra.core.lib.maps.member.falseWhenAbsentOrEmpty"}`

```
actual: (λb:boolean. literals.printBoolean b) (maps.member⟨int32⟩⟨string⟩ 3:int32 map{1:int32 = "a", 2:int32 = "b"})
expected: (λb:boolean. literals.printBoolean b) false
```

##### empty map

**Provisions**: `model.Name{"hydra.core.lib.maps.member.falseWhenAbsentOrEmpty"}`

```
actual: (λb:boolean. literals.printBoolean b) (maps.member⟨int32⟩⟨unit⟩ 1:int32 map{}⟨int32⟩⟨unit⟩)
expected: (λb:boolean. literals.printBoolean b) false
```

### testsZeroBindings

#### empty map

**Provisions**: `model.Name{"hydra.core.lib.maps.isEmpty.testsZeroBindings"}`

```
actual: (λb:boolean. literals.printBoolean b) (maps.isEmpty⟨unit⟩⟨unit⟩ map{}⟨unit⟩⟨unit⟩)
expected: (λb:boolean. literals.printBoolean b) true
```

#### non-empty map

**Provisions**: `model.Name{"hydra.core.lib.maps.isEmpty.testsZeroBindings"}`

```
actual: (λb:boolean. literals.printBoolean b) (maps.isEmpty⟨int32⟩⟨string⟩ map{1:int32 = "a"})
expected: (λb:boolean. literals.printBoolean b) false
```

### remove

#### removesKeyIfPresent

##### remove existing

**Provisions**: `model.Name{"hydra.core.lib.maps.delete.removesKeyIfPresent"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.delete⟨int32⟩⟨string⟩ 2:int32 map{1:int32 = "a", 2:int32 = "b", 3:int32 = "c"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a", 3:int32 = "c"}
```

#### noOpWhenAbsentOrEmpty

##### remove non-existing

**Provisions**: `model.Name{"hydra.core.lib.maps.delete.noOpWhenAbsentOrEmpty"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.delete⟨int32⟩⟨string⟩ 4:int32 map{1:int32 = "a", 2:int32 = "b"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a", 2:int32 = "b"}
```

##### remove from empty

**Provisions**: `model.Name{"hydra.core.lib.maps.delete.noOpWhenAbsentOrEmpty"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.delete⟨int32⟩⟨string⟩ 1:int32 map{}⟨int32⟩⟨string⟩)
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{}⟨int32⟩⟨string⟩
```

### wrapsOneBinding

#### single entry

**Provisions**: `model.Name{"hydra.core.lib.maps.singleton.wrapsOneBinding"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.singleton⟨int32⟩⟨string⟩ 42:int32 "hello")
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{42:int32 = "hello"}
```

### countsBindings

#### three entries

**Provisions**: `model.Name{"hydra.core.lib.maps.size.countsBindings"}`

```
actual: (λn:int32. literals.printInt32 n) (maps.size⟨int32⟩⟨string⟩ map{1:int32 = "a", 2:int32 = "b", 3:int32 = "c"})
expected: (λn:int32. literals.printInt32 n) 3:int32
```

#### single entry

**Provisions**: `model.Name{"hydra.core.lib.maps.size.countsBindings"}`

```
actual: (λn:int32. literals.printInt32 n) (maps.size⟨int32⟩⟨string⟩ map{42:int32 = "test"})
expected: (λn:int32. literals.printInt32 n) 1:int32
```

#### empty map

**Provisions**: `model.Name{"hydra.core.lib.maps.size.countsBindings"}`

```
actual: (λn:int32. literals.printInt32 n) (maps.size⟨unit⟩⟨unit⟩ map{}⟨unit⟩⟨unit⟩)
expected: (λn:int32. literals.printInt32 n) 0:int32
```

### toList

#### returnsPairsInKeyOrder

##### convert to pairs

**Provisions**: `model.Name{"hydra.core.lib.maps.toList.returnsPairsInKeyOrder"}`

```
actual: (λxs:list (int32, string). print.model.list⟨(int32, string)⟩
    (λp:(int32, string). print.model.pair⟨int32⟩⟨string⟩
        (λn:int32. literals.printInt32 n)
        (λs:string. literals.printString s)
        p)
    xs)
  (maps.toList⟨int32⟩⟨string⟩ map{1:int32 = "a", 2:int32 = "b"})
expected: (λxs:list (int32, string). print.model.list⟨(int32, string)⟩
    (λp:(int32, string). print.model.pair⟨int32⟩⟨string⟩
        (λn:int32. literals.printInt32 n)
        (λs:string. literals.printString s)
        p)
    xs)
  [(1:int32, "a")⟨int32⟩⟨string⟩, (2:int32, "b")⟨int32⟩⟨string⟩]
```

##### unsorted keys

**Provisions**: `model.Name{"hydra.core.lib.maps.toList.returnsPairsInKeyOrder"}`

```
actual: (λxs:list (int32, string). print.model.list⟨(int32, string)⟩
    (λp:(int32, string). print.model.pair⟨int32⟩⟨string⟩
        (λn:int32. literals.printInt32 n)
        (λs:string. literals.printString s)
        p)
    xs)
  (maps.toList⟨int32⟩⟨string⟩ map{1:int32 = "a", 2:int32 = "b", 3:int32 = "c"})
expected: (λxs:list (int32, string). print.model.list⟨(int32, string)⟩
    (λp:(int32, string). print.model.pair⟨int32⟩⟨string⟩
        (λn:int32. literals.printInt32 n)
        (λs:string. literals.printString s)
        p)
    xs)
  [(1:int32, "a")⟨int32⟩⟨string⟩, (2:int32, "b")⟨int32⟩⟨string⟩, (3:int32, "c")⟨int32⟩⟨string⟩]
```

#### emptyInput

##### empty map

**Provisions**: `model.Name{"hydra.core.lib.maps.toList.emptyInput"}`

```
actual: (λxs:list (int32, string). print.model.list⟨(int32, string)⟩
    (λp:(int32, string). print.model.pair⟨int32⟩⟨string⟩
        (λn:int32. literals.printInt32 n)
        (λs:string. literals.printString s)
        p)
    xs)
  (maps.toList⟨int32⟩⟨string⟩ map{}⟨int32⟩⟨string⟩)
expected: (λxs:list (int32, string). print.model.list⟨(int32, string)⟩
    (λp:(int32, string). print.model.pair⟨int32⟩⟨string⟩
        (λn:int32. literals.printInt32 n)
        (λs:string. literals.printString s)
        p)
    xs)
  []⟨(int32, string)⟩
```

### union

#### firstMapTakesPrecedence

##### union two maps

**Provisions**: `model.Name{"hydra.core.lib.maps.union.firstMapTakesPrecedence"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.union⟨int32⟩⟨string⟩ map{1:int32 = "a", 2:int32 = "b"} map{2:int32 = "x", 3:int32 = "c"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a", 2:int32 = "b", 3:int32 = "c"}
```

#### identityWithEmpty

##### union with empty

**Provisions**: `model.Name{"hydra.core.lib.maps.union.identityWithEmpty"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.union⟨int32⟩⟨string⟩ map{1:int32 = "a"} map{}⟨int32⟩⟨string⟩)
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a"}
```

##### empty with map

**Provisions**: `model.Name{"hydra.core.lib.maps.union.identityWithEmpty"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.union⟨int32⟩⟨string⟩ map{}⟨int32⟩⟨string⟩ map{1:int32 = "a"})
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a"}
```

### unions

#### earliestMapTakesPrecedence

##### union of multiple maps

**Provisions**: `model.Name{"hydra.core.lib.maps.unions.earliestMapTakesPrecedence"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.unions⟨int32⟩⟨string⟩
    [map{1:int32 = "a", 2:int32 = "b"}, map{2:int32 = "x", 3:int32 = "c"}, map{3:int32 = "y", 4:int32 = "d"}])
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a", 2:int32 = "b", 3:int32 = "c", 4:int32 = "d"}
```

##### union with empty maps

**Provisions**: `model.Name{"hydra.core.lib.maps.unions.earliestMapTakesPrecedence"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.unions⟨int32⟩⟨string⟩ [map{1:int32 = "a"}, map{}⟨int32⟩⟨string⟩, map{2:int32 = "b"}])
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a", 2:int32 = "b"}
```

##### single map

**Provisions**: `model.Name{"hydra.core.lib.maps.unions.earliestMapTakesPrecedence"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.unions⟨int32⟩⟨string⟩ [map{1:int32 = "a", 2:int32 = "b"}])
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{1:int32 = "a", 2:int32 = "b"}
```

#### emptyListOfMapsYieldsEmptyMap

##### empty list of maps

**Provisions**: `model.Name{"hydra.core.lib.maps.unions.emptyListOfMapsYieldsEmptyMap"}`

```
actual: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  (maps.unions⟨int32⟩⟨string⟩ []⟨map int32 string⟩)
expected: (λm:map int32 string. print.model.map⟨int32⟩⟨string⟩
    (λn:int32. literals.printInt32 n)
    (λs:string. literals.printString s)
    m)
  map{}⟨int32⟩⟨string⟩
```
