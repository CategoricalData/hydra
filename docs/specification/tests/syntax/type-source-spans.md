<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / type source spans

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

### type source spans

#### variable

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[]⟨paths.SubtypeStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a")
expected: "[0,1)"
```

#### span excludes leading whitespace

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[]⟨paths.SubtypeStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "  a")
expected: "[2,3)"
```

#### span excludes trailing whitespace

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[]⟨paths.SubtypeStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a   ")
expected: "[0,1)"
```

#### span excludes trailing comment

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[]⟨paths.SubtypeStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a # note\n")
expected: "[0,1)"
```

#### function type spans domain through codomain

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[]⟨paths.SubtypeStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a → list<b>")
expected: "[0,11)"
```

#### function domain

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[paths.SubtypeStep{functionDomain}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a → list<b>")
expected: "[0,1)"
```

#### function codomain

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[paths.SubtypeStep{functionCodomain}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a → list<b>")
expected: "[4,11)"
```

#### list element within codomain

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath
        paths.SubtypePath{[paths.SubtypeStep{functionCodomain}, paths.SubtypeStep{listElement}]}
        t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a → list<b>")
expected: "[9,10)"
```

#### path that cannot be followed yields the last type reached

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath
        paths.SubtypePath{[paths.SubtypeStep{functionDomain}, paths.SubtypeStep{listElement}]}
        t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a → list<b>")
expected: "[0,1)"
```

#### type application spans function through argument

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[]⟨paths.SubtypeStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "f x")
expected: "[0,3)"
```

#### type application argument

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[paths.SubtypeStep{applicationArgument}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "f x")
expected: "[2,3)"
```

#### strip type spans: function

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type (positions.stripTypeSpans t))
  (core.parseTypeWithSpans "a → list<b>")
expected: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type t)
  (core.parseType "a → list<b>")
```

#### strip type spans: application

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type (positions.stripTypeSpans t))
  (core.parseTypeWithSpans "f x y")
expected: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type t)
  (core.parseType "f x y")
```

#### strip type spans: record

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type (positions.stripTypeSpans t))
  (core.parseTypeWithSpans "record{x: int32, y: list<string>}")
expected: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type t)
  (core.parseType "record{x: int32, y: list<string>}")
```

#### plain type parse records no spans

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type t)
  (core.parseType "a → list<b>")
expected: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type (positions.stripTypeSpans t))
  (core.parseType "a → list<b>")
```

#### plain type parse records no spans in nested types

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type t)
  (core.parseType "record{x: list<a → b>}")
expected: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type (positions.stripTypeSpans t))
  (core.parseType "record{x: list<a → b>}")
```

#### strip spans: lambda domain

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTermWithSpans "λx:list<int32>.x")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "λx:list<int32>.x")
```

#### strip spans: type application

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTermWithSpans "f⟨int32 → int32⟩")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "f⟨int32 → int32⟩")
```

#### plain term parse records no spans in a lambda domain

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "λx:list<int32>.x")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTerm "λx:list<int32>.x")
```

#### plain term parse records no spans in a type application

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "f⟨int32 → int32⟩")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTerm "f⟨int32 → int32⟩")
```

#### plain term parse records no spans in a binding type scheme

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "let x:(int32) := 1:int32 in x")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTerm "let x:(int32) := 1:int32 in x")
```
