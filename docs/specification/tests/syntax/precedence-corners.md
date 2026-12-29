<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / precedence corners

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

### precedence corners

#### precedence: prefix ! is looser than application: !f x is !(f x)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "!f x")
expected: "!(f x)"
```

#### precedence: prefix ! is tighter than *: !a * b is (not a) * b

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "!a * b")
expected: "!a * b"
```

#### precedence: double negation prints with parentheses

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "!!a")
expected: "!(!a)"
```

#### precedence: comparisons are left-associative on input: a < b == c is (a < b) == c

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a < b == c")
expected: "(a < b) == c"
```

#### precedence: a pipeline's right side may be an operator expression, printed prefix when over-applied

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "x |> f + g")
expected: "hydra.core.lib.math.add f g x"
```

#### precedence: a lambda body extends over an operator expression

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "λx. x + 1:int32")
expected: "λx. x + 1:int32"
```

#### precedence: a keyword constructor's argument is one postfix term: left f x is (left f) x

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "left f x")
expected: "(left f) x"
```

#### precedence: a postfix annotation belongs to the keyword argument: left x@m is left (x@m)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "left x@m")
expected: "left (x@m)"
```

#### precedence: an annotated function applies to its argument without parentheses

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "(f@m) x")
expected: "f@m x"
```

#### precedence: type applications chain left and bind tighter than application

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "(f x)⟨a⟩⟨b⟩ y")
expected: "(f x)⟨a⟩⟨b⟩ y"
```
