<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.sets

Generated from the kernel test module `hydra.core.test.lib.sets` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/sets.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.literals as literals
import hydra.core.lib.math as math
import hydra.core.lib.sets as sets
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.testing as testing
```

## hydra.core.lib.sets primitives

### hasNoElements

#### empty set

**Provisions**: `model.Name{"hydra.core.lib.sets.empty.hasNoElements"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) sets.empty⟨int32⟩
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{}⟨int32⟩
```

### wrapsOneElement

#### single element

**Provisions**: `model.Name{"hydra.core.lib.sets.singleton.wrapsOneElement"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) (sets.singleton⟨int32⟩ 42:int32)
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{42:int32}
```

### fromList

#### collectsDistinctElements

##### create from list

**Provisions**: `model.Name{"hydra.core.lib.sets.fromList.collectsDistinctElements"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.fromList⟨int32⟩ [1:int32, 2:int32, 3:int32])
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32, 2:int32, 3:int32}
```

##### duplicates removed

**Provisions**: `model.Name{"hydra.core.lib.sets.fromList.collectsDistinctElements"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.fromList⟨int32⟩ [1:int32, 2:int32, 1:int32, 3:int32])
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32, 2:int32, 3:int32}
```

#### emptyListYieldsEmptySet

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.sets.fromList.emptyListYieldsEmptySet"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) (sets.fromList⟨int32⟩ []⟨int32⟩)
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{}⟨int32⟩
```

### toList

#### ordersAscending

##### convert to list

**Provisions**: `model.Name{"hydra.core.lib.sets.toList.ordersAscending"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (sets.toList⟨int32⟩ set{1:int32, 2:int32, 3:int32})
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) [1:int32, 2:int32, 3:int32]
```

##### unsorted input

**Provisions**: `model.Name{"hydra.core.lib.sets.toList.ordersAscending"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs)
  (sets.toList⟨int32⟩ set{1:int32, 2:int32, 3:int32})
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) [1:int32, 2:int32, 3:int32]
```

##### astral after BMP (code point)

**Provisions**: `model.Name{"hydra.core.lib.sets.toList.ordersAscending"}`

```
actual: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
  (sets.toList⟨string⟩ set{"～", "😀"})
expected: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs) ["～", "😀"]
```

##### U+10000 after U+E000 (code point)

**Provisions**: `model.Name{"hydra.core.lib.sets.toList.ordersAscending"}`

```
actual: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs)
  (sets.toList⟨string⟩ set{"", "𐀀"})
expected: (λxs:list string. print.model.list⟨string⟩ (λs:string. literals.printString s) xs) ["", "𐀀"]
```

##### pairs compare structurally

**Provisions**: `model.Name{"hydra.core.lib.sets.toList.ordersAscending"}`

```
actual: (λxs:list (int32, string). print.model.list⟨(int32, string)⟩
    (λp:(int32, string). print.model.pair⟨int32⟩⟨string⟩
        (λn:int32. literals.printInt32 n)
        (λs:string. literals.printString s)
        p)
    xs)
  (sets.toList⟨(int32, string)⟩ set{(2:int32, "b")⟨int32⟩⟨string⟩, (10:int32, "a")⟨int32⟩⟨string⟩})
expected: (λxs:list (int32, string). print.model.list⟨(int32, string)⟩
    (λp:(int32, string). print.model.pair⟨int32⟩⟨string⟩
        (λn:int32. literals.printInt32 n)
        (λs:string. literals.printString s)
        p)
    xs)
  [(2:int32, "b")⟨int32⟩⟨string⟩, (10:int32, "a")⟨int32⟩⟨string⟩]
```

#### emptySetYieldsEmptyList

##### empty set

**Provisions**: `model.Name{"hydra.core.lib.sets.toList.emptySetYieldsEmptyList"}`

```
actual: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) (sets.toList⟨int32⟩ set{}⟨int32⟩)
expected: (λxs:list int32. print.model.list⟨int32⟩ (λn:int32. literals.printInt32 n) xs) []⟨int32⟩
```

### insert

#### addsElement

##### insert new element

**Provisions**: `model.Name{"hydra.core.lib.sets.insert.addsElement"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.insert⟨int32⟩ 4:int32 set{1:int32, 2:int32, 3:int32})
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32, 2:int32, 3:int32, 4:int32}
```

##### insert into empty

**Provisions**: `model.Name{"hydra.core.lib.sets.insert.addsElement"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) (sets.insert⟨int32⟩ 1:int32 set{}⟨int32⟩)
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32}
```

#### noOpWhenAlreadyPresent

##### insert existing element

**Provisions**: `model.Name{"hydra.core.lib.sets.insert.noOpWhenAlreadyPresent"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.insert⟨int32⟩ 2:int32 set{1:int32, 2:int32, 3:int32})
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32, 2:int32, 3:int32}
```

### delete

#### removesElement

##### delete existing

**Provisions**: `model.Name{"hydra.core.lib.sets.delete.removesElement"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.delete⟨int32⟩ 2:int32 set{1:int32, 2:int32, 3:int32})
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32, 3:int32}
```

#### noOpWhenAbsentOrEmpty

##### delete non-existing

**Provisions**: `model.Name{"hydra.core.lib.sets.delete.noOpWhenAbsentOrEmpty"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.delete⟨int32⟩ 4:int32 set{1:int32, 2:int32, 3:int32})
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32, 2:int32, 3:int32}
```

##### delete from empty

**Provisions**: `model.Name{"hydra.core.lib.sets.delete.noOpWhenAbsentOrEmpty"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) (sets.delete⟨int32⟩ 1:int32 set{}⟨int32⟩)
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{}⟨int32⟩
```

### member

#### testsSetMembership

##### element exists

**Provisions**: `model.Name{"hydra.core.lib.sets.member.testsSetMembership"}`

```
actual: (λb:boolean. literals.printBoolean b) (sets.member⟨int32⟩ 2:int32 set{1:int32, 2:int32, 3:int32})
expected: (λb:boolean. literals.printBoolean b) true
```

#### falseWhenAbsentOrEmpty

##### element missing

**Provisions**: `model.Name{"hydra.core.lib.sets.member.falseWhenAbsentOrEmpty"}`

```
actual: (λb:boolean. literals.printBoolean b) (sets.member⟨int32⟩ 4:int32 set{1:int32, 2:int32, 3:int32})
expected: (λb:boolean. literals.printBoolean b) false
```

##### empty set

**Provisions**: `model.Name{"hydra.core.lib.sets.member.falseWhenAbsentOrEmpty"}`

```
actual: (λb:boolean. literals.printBoolean b) (sets.member⟨int32⟩ 1:int32 set{}⟨int32⟩)
expected: (λb:boolean. literals.printBoolean b) false
```

### countsElements

#### three elements

**Provisions**: `model.Name{"hydra.core.lib.sets.size.countsElements"}`

```
actual: (λn:int32. literals.printInt32 n) (sets.size⟨int32⟩ set{1:int32, 2:int32, 3:int32})
expected: (λn:int32. literals.printInt32 n) 3:int32
```

#### single element

**Provisions**: `model.Name{"hydra.core.lib.sets.size.countsElements"}`

```
actual: (λn:int32. literals.printInt32 n) (sets.size⟨int32⟩ set{42:int32})
expected: (λn:int32. literals.printInt32 n) 1:int32
```

#### empty set

**Provisions**: `model.Name{"hydra.core.lib.sets.size.countsElements"}`

```
actual: (λn:int32. literals.printInt32 n) (sets.size⟨unit⟩ set{}⟨unit⟩)
expected: (λn:int32. literals.printInt32 n) 0:int32
```

### testsZeroSize

#### empty set

**Provisions**: `model.Name{"hydra.core.lib.sets.isEmpty.testsZeroSize"}`

```
actual: (λb:boolean. literals.printBoolean b) (sets.isEmpty⟨unit⟩ set{}⟨unit⟩)
expected: (λb:boolean. literals.printBoolean b) true
```

#### non-empty set

**Provisions**: `model.Name{"hydra.core.lib.sets.isEmpty.testsZeroSize"}`

```
actual: (λb:boolean. literals.printBoolean b) (sets.isEmpty⟨int32⟩ set{1:int32, 2:int32})
expected: (λb:boolean. literals.printBoolean b) false
```

### union

#### keepsElementsInEither

##### union two sets

**Provisions**: `model.Name{"hydra.core.lib.sets.union.keepsElementsInEither"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.union⟨int32⟩ set{1:int32, 2:int32} set{2:int32, 3:int32})
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32, 2:int32, 3:int32}
```

#### identityWhenEitherEmpty

##### union with empty

**Provisions**: `model.Name{"hydra.core.lib.sets.union.identityWhenEitherEmpty"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.union⟨int32⟩ set{1:int32, 2:int32} set{}⟨int32⟩)
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32, 2:int32}
```

##### empty with non-empty

**Provisions**: `model.Name{"hydra.core.lib.sets.union.identityWhenEitherEmpty"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.union⟨int32⟩ set{}⟨int32⟩ set{1:int32, 2:int32})
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32, 2:int32}
```

### unions

#### keepsElementsInAny

##### union of multiple sets

**Provisions**: `model.Name{"hydra.core.lib.sets.unions.keepsElementsInAny"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.unions⟨int32⟩ [set{1:int32, 2:int32}, set{2:int32, 3:int32}, set{3:int32, 4:int32}])
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32, 2:int32, 3:int32, 4:int32}
```

##### union with empty sets

**Provisions**: `model.Name{"hydra.core.lib.sets.unions.keepsElementsInAny"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.unions⟨int32⟩ [set{1:int32, 2:int32}, set{}⟨int32⟩, set{3:int32}])
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32, 2:int32, 3:int32}
```

##### single set

**Provisions**: `model.Name{"hydra.core.lib.sets.unions.keepsElementsInAny"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.unions⟨int32⟩ [set{1:int32, 2:int32, 3:int32}])
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32, 2:int32, 3:int32}
```

#### emptyListOfSetsYieldsEmptySet

##### empty list of sets

**Provisions**: `model.Name{"hydra.core.lib.sets.unions.emptyListOfSetsYieldsEmptySet"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) (sets.unions⟨int32⟩ []⟨set int32⟩)
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{}⟨int32⟩
```

### intersection

#### keepsElementsInBoth

##### common elements

**Provisions**: `model.Name{"hydra.core.lib.sets.intersection.keepsElementsInBoth"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.intersection⟨int32⟩ set{1:int32, 2:int32, 3:int32} set{2:int32, 3:int32, 4:int32})
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{2:int32, 3:int32}
```

#### emptyWhenNoOverlapOrEitherEmpty

##### no common elements

**Provisions**: `model.Name{"hydra.core.lib.sets.intersection.emptyWhenNoOverlapOrEitherEmpty"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.intersection⟨int32⟩ set{1:int32, 2:int32} set{3:int32, 4:int32})
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{}⟨int32⟩
```

##### intersection with empty

**Provisions**: `model.Name{"hydra.core.lib.sets.intersection.emptyWhenNoOverlapOrEitherEmpty"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.intersection⟨int32⟩ set{1:int32, 2:int32} set{}⟨int32⟩)
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{}⟨int32⟩
```

### difference

#### removesElementsOfSecondSet

##### remove elements

**Provisions**: `model.Name{"hydra.core.lib.sets.difference.removesElementsOfSecondSet"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.difference⟨int32⟩ set{1:int32, 2:int32, 3:int32} set{2:int32, 4:int32})
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32, 3:int32}
```

##### no overlap

**Provisions**: `model.Name{"hydra.core.lib.sets.difference.removesElementsOfSecondSet"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.difference⟨int32⟩ set{1:int32, 2:int32} set{3:int32, 4:int32})
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32, 2:int32}
```

#### identityWhenSecondEmpty

##### difference with empty

**Provisions**: `model.Name{"hydra.core.lib.sets.difference.identityWhenSecondEmpty"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.difference⟨int32⟩ set{1:int32, 2:int32} set{}⟨int32⟩)
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{1:int32, 2:int32}
```

### map

#### appliesFunctionToEachElement

##### map function

**Provisions**: `model.Name{"hydra.core.lib.sets.map.appliesFunctionToEachElement"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.map⟨int32⟩⟨int32⟩ (λx:int32. math.mul⟨int32⟩ x 2:int32) set{1:int32, 2:int32, 3:int32})
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{2:int32, 4:int32, 6:int32}
```

#### emptyInput

##### map on empty

**Provisions**: `model.Name{"hydra.core.lib.sets.map.emptyInput"}`

```
actual: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s)
  (sets.map⟨int32⟩⟨int32⟩ (λx:int32. math.mul⟨int32⟩ x 2:int32) set{}⟨int32⟩)
expected: (λs:set int32. print.model.set⟨int32⟩ (λn:int32. literals.printInt32 n) s) set{}⟨int32⟩
```
