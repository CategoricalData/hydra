<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / operator printing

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

### operator printing

#### print: add prints infix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a + b")
expected: "a + b"
```

#### print: sub prints infix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a - b")
expected: "a - b"
```

#### print: mul prints infix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a * b")
expected: "a * b"
```

#### print: divide prints infix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a / b")
expected: "a / b"
```

#### print: equal prints infix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a == b")
expected: "a == b"
```

#### print: lt prints infix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a < b")
expected: "a < b"
```

#### print: lte prints infix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a <= b")
expected: "a <= b"
```

#### print: gt prints infix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a > b")
expected: "a > b"
```

#### print: gte prints infix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a >= b")
expected: "a >= b"
```

#### print: and prints infix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a && b")
expected: "a && b"
```

#### print: or prints infix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a || b")
expected: "a || b"
```

#### print: not prints prefix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "!a")
expected: "!a"
```

#### print: sub of a negative literal

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a - -1:int32")
expected: "a - -1:int32"
```

#### print: sub from a negative literal

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "-1:int32 - a")
expected: "-1:int32 - a"
```

#### print: left-associative sub: no parens

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a - b - c")
expected: "a - b - c"
```

#### print: right-nested sub keeps parens

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a - (b - c)")
expected: "a - (b - c)"
```

#### print: mul binds tighter than add

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a + b * c")
expected: "a + b * c"
```

#### print: add under mul keeps parens

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "(a + b) * c")
expected: "(a + b) * c"
```

#### print: comparison of arithmetic

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a + b < c * d")
expected: "a + b < c * d"
```

#### print: comparison operand of a comparison keeps parens

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "(a < b) == c")
expected: "(a < b) == c"
```

#### print: not over a comparison keeps parens

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "!(a < b)")
expected: "!(a < b)"
```

#### print: not over an application keeps parens

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "!(f x)")
expected: "!(f x)"
```

#### print: and binds tighter than or (left)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a && b || c")
expected: "a && b || c"
```

#### print: and binds tighter than or (right)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a || b && c")
expected: "a || b && c"
```

#### print: or under and keeps parens

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "(a || b) && c")
expected: "(a || b) && c"
```

#### print: and is right-associative: no parens

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a && b && c")
expected: "a && b && c"
```

#### print: left-nested and keeps parens

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "(a && b) && c")
expected: "(a && b) && c"
```

#### print: or is right-associative: no parens

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a || b || c")
expected: "a || b || c"
```

#### print: left-nested or keeps parens

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "(a || b) || c")
expected: "(a || b) || c"
```

#### print: applications as operands

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "f x + g y")
expected: "f x + g y"
```

#### print: operator as an argument keeps parens

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "f (a + b)")
expected: "f (a + b)"
```

#### print: an operator applied to an extra argument stays prefix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "(a + b) c")
expected: "hydra.core.lib.math.add a b c"
```

#### print: operator in a list

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "[a + b, c]")
expected: "[a + b, c]"
```

#### print: partially applied add stays prefix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "hydra.core.lib.math.add a")
expected: "hydra.core.lib.math.add a"
```

#### print: over-applied add stays prefix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "hydra.core.lib.math.add a b c")
expected: "hydra.core.lib.math.add a b c"
```

#### print: unapplied lt stays prefix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "hydra.core.lib.ordering.lt")
expected: "hydra.core.lib.ordering.lt"
```

#### print: over-applied not stays prefix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "hydra.core.lib.logic.not a b")
expected: "hydra.core.lib.logic.not a b"
```

#### print: partially applied and stays prefix

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "hydra.core.lib.logic.and a")
expected: "hydra.core.lib.logic.and a"
```

#### print-parse-print: add

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe2:string. e2)
      (λt3:model.Term. print.model.term t3)
      (core.parseTerm (print.model.term t2)))
  (core.parseTerm "a + b")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a + b")
```

#### print-parse-print: sub

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe2:string. e2)
      (λt3:model.Term. print.model.term t3)
      (core.parseTerm (print.model.term t2)))
  (core.parseTerm "a - b")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a - b")
```

#### print-parse-print: mul

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe2:string. e2)
      (λt3:model.Term. print.model.term t3)
      (core.parseTerm (print.model.term t2)))
  (core.parseTerm "a * b")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a * b")
```

#### print-parse-print: divide

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe2:string. e2)
      (λt3:model.Term. print.model.term t3)
      (core.parseTerm (print.model.term t2)))
  (core.parseTerm "a / b")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a / b")
```

#### print-parse-print: equal

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe2:string. e2)
      (λt3:model.Term. print.model.term t3)
      (core.parseTerm (print.model.term t2)))
  (core.parseTerm "a == b")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a == b")
```

#### print-parse-print: lt

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe2:string. e2)
      (λt3:model.Term. print.model.term t3)
      (core.parseTerm (print.model.term t2)))
  (core.parseTerm "a < b")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a < b")
```

#### print-parse-print: lte

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe2:string. e2)
      (λt3:model.Term. print.model.term t3)
      (core.parseTerm (print.model.term t2)))
  (core.parseTerm "a <= b")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a <= b")
```

#### print-parse-print: gt

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe2:string. e2)
      (λt3:model.Term. print.model.term t3)
      (core.parseTerm (print.model.term t2)))
  (core.parseTerm "a > b")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a > b")
```

#### print-parse-print: gte

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe2:string. e2)
      (λt3:model.Term. print.model.term t3)
      (core.parseTerm (print.model.term t2)))
  (core.parseTerm "a >= b")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a >= b")
```

#### print-parse-print: and

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe2:string. e2)
      (λt3:model.Term. print.model.term t3)
      (core.parseTerm (print.model.term t2)))
  (core.parseTerm "a && b")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a && b")
```

#### print-parse-print: or

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe2:string. e2)
      (λt3:model.Term. print.model.term t3)
      (core.parseTerm (print.model.term t2)))
  (core.parseTerm "a || b")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a || b")
```

#### print-parse-print: not

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe2:string. e2)
      (λt3:model.Term. print.model.term t3)
      (core.parseTerm (print.model.term t2)))
  (core.parseTerm "!a")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "!a")
```

#### print-parse-print: a nested mixed expression

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe2:string. e2)
      (λt3:model.Term. print.model.term t3)
      (core.parseTerm (print.model.term t2)))
  (core.parseTerm "!(a + b < c * d) && (e || f) && g - -1:int32 >= h / i")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "!(a + b < c * d) && (e || f) && g - -1:int32 >= h / i")
```
