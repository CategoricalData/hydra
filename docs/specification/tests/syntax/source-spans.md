<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / source spans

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

### source spans

#### literal

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "42:int32")
expected: "[0,8)"
```

#### span excludes leading whitespace

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "  x")
expected: "[2,3)"
```

#### span excludes trailing whitespace

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "x   ")
expected: "[0,1)"
```

#### span excludes trailing comment

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "x # note\n")
expected: "[0,1)"
```

#### application spans function through argument

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "f x")
expected: "[0,3)"
```

#### chained application

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "f x y")
expected: "[0,5)"
```

#### application function

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[paths.SubtermStep{applicationFunction}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "f x")
expected: "[0,1)"
```

#### application argument

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[paths.SubtermStep{applicationArgument}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "f x")
expected: "[2,3)"
```

#### nested application argument

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath
        paths.SubtermPath{[paths.SubtermStep{applicationFunction}, paths.SubtermStep{applicationArgument}]}
        t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "f g x")
expected: "[2,3)"
```

#### list element

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[paths.SubtermStep{listElement = 1:int32}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "[1:int32, 22:int32]")
expected: "[10,18)"
```

#### lambda body

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[paths.SubtermStep{lambdaBody}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "λx . x")
expected: "[5,6)"
```

#### path that cannot be followed yields the last node reached

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[paths.SubtermStep{lambdaBody}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "f x")
expected: "[0,3)"
```

#### parenthesized term

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "(x)")
expected: "[0,3)"
```

#### do block spans the whole construct

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "do either { x := f a, g x }")
expected: "[0,27)"
```

#### do clause expression keeps its own span

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath
        paths.SubtermPath{[paths.SubtermStep{applicationFunction}, paths.SubtermStep{applicationArgument}]}
        t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "do either { x := f a, g x }")
expected: "[17,20)"
```

#### do result expression keeps its own span

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath
        paths.SubtermPath{[paths.SubtermStep{applicationArgument}, paths.SubtermStep{lambdaBody}]}
        t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "do either { x := f a, g x }")
expected: "[22,25)"
```

#### do bind primitive falls back to the do block's span

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath
        paths.SubtermPath{[paths.SubtermStep{applicationFunction}, paths.SubtermStep{applicationFunction}]}
        t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "do either { x := f a, g x }")
expected: "[0,27)"
```

#### strip spans: do block

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTermWithSpans "do either { x := f a, g x }")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "do either { x := f a, g x }")
```

#### strip spans: application

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTermWithSpans "f x y")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "f x y")
```

#### strip spans: lambda

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTermWithSpans "λx . f x")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "λx . f x")
```

#### strip spans: list

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTermWithSpans "[1:int32, 2:int32]")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "[1:int32, 2:int32]")
```

#### plain parse records no spans

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.termSpan t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTerm "f x")
expected: "none"
```
