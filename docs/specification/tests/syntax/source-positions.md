<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / source positions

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

### source positions

#### start of text

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "abc" 0:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "abc" 0:int32))]
expected: "0:0"
```

#### within first line

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "abc" 2:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "abc" 2:int32))]
expected: "0:2"
```

#### end of text

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "abc" 3:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "abc" 3:int32))]
expected: "0:3"
```

#### after LF

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "ab\ncd" 3:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "ab\ncd" 3:int32))]
expected: "1:0"
```

#### within second line

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "ab\ncd" 4:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "ab\ncd" 4:int32))]
expected: "1:1"
```

#### at the LF itself

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "ab\ncd" 2:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "ab\ncd" 2:int32))]
expected: "0:2"
```

#### after CR LF counts one line break

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "ab\r\ncd" 4:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "ab\r\ncd" 4:int32))]
expected: "1:0"
```

#### between CR and LF

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "ab\r\ncd" 3:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "ab\r\ncd" 3:int32))]
expected: "0:3"
```

#### lone CR is a line break

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "ab\rcd" 3:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "ab\rcd" 3:int32))]
expected: "1:0"
```

#### blank lines

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "a\n\n\nb" 4:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "a\n\n\nb" 4:int32))]
expected: "3:0"
```

#### BMP non-ASCII is one UTF-16 unit

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "éa" 2:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "éa" 2:int32))]
expected: "0:2"
```

#### astral codepoint is two UTF-16 units

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "😀a" 2:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "😀a" 2:int32))]
expected: "0:3"
```

#### astral codepoint then next line

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "😀\na" 2:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "😀\na" 2:int32))]
expected: "1:0"
```

#### offset beyond end is clamped

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "ab" 10:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "ab" 10:int32))]
expected: "0:2"
```

#### empty text

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "" 0:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "" 0:int32))]
expected: "0:0"
```
