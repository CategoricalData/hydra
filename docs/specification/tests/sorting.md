<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.sorting

Generated from the kernel test module `hydra.core.test.sorting` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/sorting.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.lib.literals as literals
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.sorting as sorting
import hydra.core.testing as testing
```

## sorting

### topological sort

#### empty set

```
actual: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (sorting.topologicalSort⟨int32⟩ []⟨(int32, list int32)⟩)
expected: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (right ([]⟨int32⟩))⟨list (list int32)⟩⟨list int32⟩
```

#### singleton set

```
actual: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (sorting.topologicalSort⟨int32⟩ [(1:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩])
expected: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (right [1:int32])⟨list (list int32)⟩⟨list int32⟩
```

#### discrete set with multiple elements

```
actual: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (sorting.topologicalSort⟨int32⟩
    [
      (3:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩,
      (1:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩,
      (2:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩])
expected: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (right [1:int32, 2:int32, 3:int32])⟨list (list int32)⟩⟨list int32⟩
```

#### linked list

```
actual: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (sorting.topologicalSort⟨int32⟩
    [
      (3:int32, [1:int32])⟨int32⟩⟨list int32⟩,
      (2:int32, [3:int32])⟨int32⟩⟨list int32⟩,
      (1:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩])
expected: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (right [1:int32, 3:int32, 2:int32])⟨list (list int32)⟩⟨list int32⟩
```

#### binary tree

```
actual: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (sorting.topologicalSort⟨int32⟩
    [
      (3:int32, [1:int32, 4:int32])⟨int32⟩⟨list int32⟩,
      (4:int32, [6:int32, 2:int32])⟨int32⟩⟨list int32⟩,
      (1:int32, [5:int32])⟨int32⟩⟨list int32⟩,
      (2:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩,
      (6:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩,
      (5:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩])
expected: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (right [5:int32, 1:int32, 2:int32, 6:int32, 4:int32, 3:int32])⟨list (list int32)⟩⟨list int32⟩
```

#### two trees

```
actual: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (sorting.topologicalSort⟨int32⟩
    [
      (3:int32, [1:int32, 4:int32])⟨int32⟩⟨list int32⟩,
      (5:int32, [6:int32, 2:int32])⟨int32⟩⟨list int32⟩,
      (2:int32, [7:int32])⟨int32⟩⟨list int32⟩,
      (1:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩,
      (4:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩,
      (6:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩,
      (7:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩])
expected: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (right [1:int32, 7:int32, 2:int32, 4:int32, 3:int32, 6:int32, 5:int32])⟨list (list int32)⟩⟨list int32⟩
```

#### diamond DAG

```
actual: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (sorting.topologicalSort⟨int32⟩
    [
      (1:int32, [3:int32, 4:int32])⟨int32⟩⟨list int32⟩,
      (3:int32, [2:int32])⟨int32⟩⟨list int32⟩,
      (4:int32, [2:int32])⟨int32⟩⟨list int32⟩,
      (2:int32, [5:int32])⟨int32⟩⟨list int32⟩,
      (5:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩])
expected: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (right [5:int32, 2:int32, 3:int32, 4:int32, 1:int32])⟨list (list int32)⟩⟨list int32⟩
```

#### two-node cycle

```
actual: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (sorting.topologicalSort⟨int32⟩ [(1:int32, [2:int32])⟨int32⟩⟨list int32⟩, (2:int32, [1:int32])⟨int32⟩⟨list int32⟩])
expected: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (left [[1:int32, 2:int32]])⟨list (list int32)⟩⟨list int32⟩
```

#### cycle with incoming and outgoing edges

```
actual: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (sorting.topologicalSort⟨int32⟩
    [
      (1:int32, [3:int32])⟨int32⟩⟨list int32⟩,
      (3:int32, [2:int32])⟨int32⟩⟨list int32⟩,
      (2:int32, [3:int32, 4:int32])⟨int32⟩⟨list int32⟩,
      (4:int32, [5:int32])⟨int32⟩⟨list int32⟩,
      (5:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩])
expected: eithers.either⟨list (list int32)⟩⟨list int32⟩⟨string⟩
  (λcs:list (list int32). strings.concat2
      "left("
      (strings.concat2
        (print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) cs)
        ")"))
  (λxs:list int32. strings.concat2 "right(" (strings.concat2 (print.model.list⟨int32⟩ literals.printInt32 xs) ")"))
  (left [[2:int32, 3:int32]])⟨list (list int32)⟩⟨list int32⟩
```

### topological sort SCC

#### empty set

```
actual: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  (sorting.topologicalSortComponents⟨int32⟩ []⟨(int32, list int32)⟩)
expected: print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) []⟨list int32⟩
```

#### singleton set

```
actual: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  (sorting.topologicalSortComponents⟨int32⟩ [(1:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩])
expected: print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) [[1:int32]]
```

#### discrete set with multiple elements

```
actual: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  (sorting.topologicalSortComponents⟨int32⟩
    [
      (3:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩,
      (1:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩,
      (2:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩])
expected: print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) [[1:int32], [2:int32], [3:int32]]
```

#### single two-element component #1

```
actual: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  (sorting.topologicalSortComponents⟨int32⟩
    [(1:int32, [2:int32])⟨int32⟩⟨list int32⟩, (2:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩])
expected: print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) [[2:int32], [1:int32]]
```

#### single two-element component #2

```
actual: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  (sorting.topologicalSortComponents⟨int32⟩
    [(2:int32, [1:int32])⟨int32⟩⟨list int32⟩, (1:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩])
expected: print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) [[1:int32], [2:int32]]
```

#### multiple-element component

```
actual: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  (sorting.topologicalSortComponents⟨int32⟩
    [
      (2:int32, [1:int32, 3:int32])⟨int32⟩⟨list int32⟩,
      (1:int32, [3:int32])⟨int32⟩⟨list int32⟩,
      (3:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩])
expected: print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) [[3:int32], [1:int32], [2:int32]]
```

#### cycle of two nodes #1

```
actual: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  (sorting.topologicalSortComponents⟨int32⟩
    [(1:int32, [2:int32])⟨int32⟩⟨list int32⟩, (2:int32, [1:int32])⟨int32⟩⟨list int32⟩])
expected: print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) [[1:int32, 2:int32]]
```

#### cycle of two nodes #2

```
actual: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  (sorting.topologicalSortComponents⟨int32⟩
    [(2:int32, [1:int32])⟨int32⟩⟨list int32⟩, (1:int32, [2:int32])⟨int32⟩⟨list int32⟩])
expected: print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) [[1:int32, 2:int32]]
```

#### cycle of three nodes #1

```
actual: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  (sorting.topologicalSortComponents⟨int32⟩
    [
      (1:int32, [2:int32])⟨int32⟩⟨list int32⟩,
      (2:int32, [3:int32])⟨int32⟩⟨list int32⟩,
      (3:int32, [1:int32])⟨int32⟩⟨list int32⟩])
expected: print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) [[1:int32, 2:int32, 3:int32]]
```

#### cycle of three nodes #2

```
actual: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  (sorting.topologicalSortComponents⟨int32⟩
    [
      (2:int32, [1:int32])⟨int32⟩⟨list int32⟩,
      (3:int32, [2:int32])⟨int32⟩⟨list int32⟩,
      (1:int32, [3:int32])⟨int32⟩⟨list int32⟩])
expected: print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) [[1:int32, 2:int32, 3:int32]]
```

#### multiple disconnected cycles

```
actual: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  (sorting.topologicalSortComponents⟨int32⟩
    [
      (200:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩,
      (100:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩,
      (300:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩,
      (10:int32, [20:int32])⟨int32⟩⟨list int32⟩,
      (20:int32, [10:int32])⟨int32⟩⟨list int32⟩,
      (1:int32, [2:int32])⟨int32⟩⟨list int32⟩,
      (2:int32, [3:int32])⟨int32⟩⟨list int32⟩,
      (3:int32, [1:int32])⟨int32⟩⟨list int32⟩])
expected: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  [[1:int32, 2:int32, 3:int32], [10:int32, 20:int32], [100:int32], [200:int32], [300:int32]]
```

#### complex cycles

```
actual: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  (sorting.topologicalSortComponents⟨int32⟩
    [
      (1:int32, [2:int32, 3:int32])⟨int32⟩⟨list int32⟩,
      (2:int32, [3:int32])⟨int32⟩⟨list int32⟩,
      (3:int32, [1:int32])⟨int32⟩⟨list int32⟩])
expected: print.model.list⟨list int32⟩ (print.model.list⟨int32⟩ literals.printInt32) [[1:int32, 2:int32, 3:int32]]
```

#### chain of three SCCs

```
actual: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  (sorting.topologicalSortComponents⟨int32⟩
    [
      (1:int32, [2:int32, 10:int32])⟨int32⟩⟨list int32⟩,
      (2:int32, [3:int32])⟨int32⟩⟨list int32⟩,
      (3:int32, [1:int32])⟨int32⟩⟨list int32⟩,
      (10:int32, [20:int32])⟨int32⟩⟨list int32⟩,
      (20:int32, [100:int32, 10:int32])⟨int32⟩⟨list int32⟩,
      (100:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩])
expected: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  [[100:int32], [10:int32, 20:int32], [1:int32, 2:int32, 3:int32]]
```

#### SCCs with dependencies to/from non-SCC nodes

```
actual: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  (sorting.topologicalSortComponents⟨int32⟩
    [
      (1:int32, [2:int32, 3:int32, 10:int32])⟨int32⟩⟨list int32⟩,
      (2:int32, [3:int32])⟨int32⟩⟨list int32⟩,
      (3:int32, [1:int32])⟨int32⟩⟨list int32⟩,
      (10:int32, [20:int32, 30:int32])⟨int32⟩⟨list int32⟩,
      (20:int32, [30:int32])⟨int32⟩⟨list int32⟩,
      (30:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩,
      (100:int32, [200:int32, 2:int32])⟨int32⟩⟨list int32⟩,
      (200:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩,
      (300:int32, [100:int32])⟨int32⟩⟨list int32⟩,
      (1000:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩,
      (2000:int32, []⟨int32⟩)⟨int32⟩⟨list int32⟩])
expected: print.model.list⟨list int32⟩
  (print.model.list⟨int32⟩ literals.printInt32)
  [
    [30:int32],
    [20:int32],
    [10:int32],
    [1:int32, 2:int32, 3:int32],
    [200:int32],
    [100:int32],
    [300:int32],
    [1000:int32],
    [2000:int32]]
```
