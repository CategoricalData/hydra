<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.regex

Generated from the kernel test module `hydra.core.test.lib.regex` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/regex.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.reduction as reduction
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
```

## hydra.core.lib.regex primitives

### matches

#### isWholeStringAnchored

##### exact match

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.isWholeStringAnchored"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "hello"}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### partial content does not match

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.isWholeStringAnchored"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[a-z]+"}}}},
        argument = model.Term{literal = model.Literal{string = "hello123"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### mixed pattern

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.isWholeStringAnchored"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[a-z]+[0-9]+"}}}},
        argument = model.Term{literal = model.Literal{string = "hello123"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### testsMinimalCoreGrammar

##### pattern match

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[a-z]+"}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### digit pattern

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[0-9]+"}}}},
        argument = model.Term{literal = model.Literal{string = "12345"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### empty pattern matches empty

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = ""}}}},
        argument = model.Term{literal = model.Literal{string = ""}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### star matches empty

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a*"}}}},
        argument = model.Term{literal = model.Literal{string = ""}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### alternation

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "cat|dog"}}}},
        argument = model.Term{literal = model.Literal{string = "cat"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### alternation second

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "cat|dog"}}}},
        argument = model.Term{literal = model.Literal{string = "dog"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### quantifier

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "ab?c"}}}},
        argument = model.Term{literal = model.Literal{string = "ac"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### quantifier with optional

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "ab?c"}}}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### falseWhenNoMatchOrIllFormed

##### no match

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.falseWhenNoMatchOrIllFormed"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[0-9]+"}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### empty pattern does not match non-empty

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.falseWhenNoMatchOrIllFormed"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = ""}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### alternation no match

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.falseWhenNoMatchOrIllFormed"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "cat|dog"}}}},
        argument = model.Term{literal = model.Literal{string = "bird"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

### find

#### returnsLeftmostLongestMatch

##### simple find

**Provisions**: `model.Name{"hydra.core.lib.regex.find.returnsLeftmostLongestMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.find"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[0-9]+"}}}},
        argument = model.Term{literal = model.Literal{string = "abc123def"}}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = "123"}}}
```

##### find first

**Provisions**: `model.Name{"hydra.core.lib.regex.find.returnsLeftmostLongestMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.find"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[a-z]+"}}}},
        argument = model.Term{literal = model.Literal{string = "123abc456def"}}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = "abc"}}}
```

##### full match

**Provisions**: `model.Name{"hydra.core.lib.regex.find.returnsLeftmostLongestMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.find"}},
            argument = model.Term{
              literal = model.Literal{
                string = ".*"}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = "hello"}}}
```

#### noneWhenNoMatch

##### no match

**Provisions**: `model.Name{"hydra.core.lib.regex.find.noneWhenNoMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.find"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[0-9]+"}}}},
        argument = model.Term{literal = model.Literal{string = "abcdef"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### empty input

**Provisions**: `model.Name{"hydra.core.lib.regex.find.noneWhenNoMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.find"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[0-9]+"}}}},
        argument = model.Term{literal = model.Literal{string = ""}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### findAll

#### returnsAllNonOverlappingMatchesInOrder

##### multiple matches

**Provisions**: `model.Name{"hydra.core.lib.regex.findAll.returnsAllNonOverlappingMatchesInOrder"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.findAll"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[0-9]+"}}}},
        argument = model.Term{literal = model.Literal{string = "a1b2c3"}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "1"}},
      model.Term{literal = model.Literal{string = "2"}},
      model.Term{literal = model.Literal{string = "3"}}]}
```

##### overlapping words

**Provisions**: `model.Name{"hydra.core.lib.regex.findAll.returnsAllNonOverlappingMatchesInOrder"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.findAll"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[a-z]+"}}}},
        argument = model.Term{literal = model.Literal{string = "abc def ghi"}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "abc"}},
      model.Term{literal = model.Literal{string = "def"}},
      model.Term{literal = model.Literal{string = "ghi"}}]}
```

##### single match

**Provisions**: `model.Name{"hydra.core.lib.regex.findAll.returnsAllNonOverlappingMatchesInOrder"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.findAll"}},
            argument = model.Term{
              literal = model.Literal{
                string = "hello"}}}},
        argument = model.Term{
          literal = model.Literal{
            string = "say hello world"}}}})
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "hello"}}]}
```

#### emptyListWhenNoMatch

##### no matches

**Provisions**: `model.Name{"hydra.core.lib.regex.findAll.emptyListWhenNoMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.findAll"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[0-9]+"}}}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

### replace

#### replacesLeftmostLongestMatch

##### basic replace

**Provisions**: `model.Name{"hydra.core.lib.regex.replace.replacesLeftmostLongestMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.regex.replace"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "[0-9]+"}}}},
            argument = model.Term{
              literal = model.Literal{
                string = "X"}}}},
        argument = model.Term{literal = model.Literal{string = "abc123def456"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "abcXdef456"}}
```

##### replace at start

**Provisions**: `model.Name{"hydra.core.lib.regex.replace.replacesLeftmostLongestMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.regex.replace"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "^[a-z]+"}}}},
            argument = model.Term{
              literal = model.Literal{
                string = "X"}}}},
        argument = model.Term{literal = model.Literal{string = "abc123"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "X123"}}
```

##### empty replacement

**Provisions**: `model.Name{"hydra.core.lib.regex.replace.replacesLeftmostLongestMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.regex.replace"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "[0-9]+"}}}},
            argument = model.Term{
              literal = model.Literal{
                string = ""}}}},
        argument = model.Term{literal = model.Literal{string = "abc123def"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "abcdef"}}
```

#### unchangedWhenNoMatch

##### no match

**Provisions**: `model.Name{"hydra.core.lib.regex.replace.unchangedWhenNoMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.regex.replace"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "[0-9]+"}}}},
            argument = model.Term{
              literal = model.Literal{
                string = "X"}}}},
        argument = model.Term{literal = model.Literal{string = "abcdef"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "abcdef"}}
```

### replaceAll

#### replacesEveryNonOverlappingMatch

##### replace all digits

**Provisions**: `model.Name{"hydra.core.lib.regex.replaceAll.replacesEveryNonOverlappingMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.regex.replaceAll"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "[0-9]+"}}}},
            argument = model.Term{
              literal = model.Literal{
                string = "X"}}}},
        argument = model.Term{literal = model.Literal{string = "a1b2c3"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "aXbXcX"}}
```

##### replace all words

**Provisions**: `model.Name{"hydra.core.lib.regex.replaceAll.replacesEveryNonOverlappingMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.regex.replaceAll"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "[a-z]+"}}}},
            argument = model.Term{
              literal = model.Literal{
                string = "X"}}}},
        argument = model.Term{literal = model.Literal{string = "abc 123 def"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "X 123 X"}}
```

##### empty replacement

**Provisions**: `model.Name{"hydra.core.lib.regex.replaceAll.replacesEveryNonOverlappingMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.regex.replaceAll"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "[0-9]+"}}}},
            argument = model.Term{
              literal = model.Literal{
                string = ""}}}},
        argument = model.Term{literal = model.Literal{string = "a1b2c3"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "abc"}}
```

#### unchangedWhenNoMatch

##### no match

**Provisions**: `model.Name{"hydra.core.lib.regex.replaceAll.unchangedWhenNoMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.regex.replaceAll"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "[0-9]+"}}}},
            argument = model.Term{
              literal = model.Literal{
                string = "X"}}}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "abc"}}
```

### split

#### splitsOnEveryNonOverlappingMatch

##### split on comma

**Provisions**: `model.Name{"hydra.core.lib.regex.split.splitsOnEveryNonOverlappingMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.split"}},
            argument = model.Term{
              literal = model.Literal{
                string = ","}}}},
        argument = model.Term{literal = model.Literal{string = "a,b,c"}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "a"}},
      model.Term{literal = model.Literal{string = "b"}},
      model.Term{literal = model.Literal{string = "c"}}]}
```

##### split on spaces

**Provisions**: `model.Name{"hydra.core.lib.regex.split.splitsOnEveryNonOverlappingMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.split"}},
            argument = model.Term{
              literal = model.Literal{
                string = " +"}}}},
        argument = model.Term{literal = model.Literal{string = "a b  c"}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "a"}},
      model.Term{literal = model.Literal{string = "b"}},
      model.Term{literal = model.Literal{string = "c"}}]}
```

##### split on digits

**Provisions**: `model.Name{"hydra.core.lib.regex.split.splitsOnEveryNonOverlappingMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.split"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[0-9]+"}}}},
        argument = model.Term{literal = model.Literal{string = "a1b2c"}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "a"}},
      model.Term{literal = model.Literal{string = "b"}},
      model.Term{literal = model.Literal{string = "c"}}]}
```

##### trailing delimiter

**Provisions**: `model.Name{"hydra.core.lib.regex.split.splitsOnEveryNonOverlappingMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.split"}},
            argument = model.Term{
              literal = model.Literal{
                string = ","}}}},
        argument = model.Term{literal = model.Literal{string = "a,b,"}}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "a"}},
      model.Term{literal = model.Literal{string = "b"}},
      model.Term{literal = model.Literal{string = ""}}]}
```

#### singleElementListWhenNoMatchOrIllFormed

##### no match

**Provisions**: `model.Name{"hydra.core.lib.regex.split.singleElementListWhenNoMatchOrIllFormed"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.split"}},
            argument = model.Term{
              literal = model.Literal{
                string = ","}}}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "abc"}}]}
```

### conformance (docs/specification/regex.md)

#### dot includes newline

##### dot matches newline

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a.b"}}}},
        argument = model.Term{literal = model.Literal{string = "a\nb"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### dot-star spans newline

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a.*b"}}}},
        argument = model.Term{literal = model.Literal{string = "a\nx\ny\nb"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### find dot matches newline char

**Provisions**: `model.Name{"hydra.core.lib.regex.find.returnsLeftmostLongestMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.find"}},
            argument = model.Term{
              literal = model.Literal{
                string = "."}}}},
        argument = model.Term{literal = model.Literal{string = "\n"}}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = "\n"}}}
```

##### explicit non-newline class excludes it

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a[^\n]b"}}}},
        argument = model.Term{literal = model.Literal{string = "a\nb"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### explicit non-newline class matches other chars

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a[^\n]b"}}}},
        argument = model.Term{literal = model.Literal{string = "aXb"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### leftmost-longest match preference

##### alternation prefers the longer branch

**Provisions**: `model.Name{"hydra.core.lib.regex.find.returnsLeftmostLongestMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.find"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a|ab"}}}},
        argument = model.Term{literal = model.Literal{string = "ab"}}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = "ab"}}}
```

##### alternation longer-branch-first is equivalent

**Provisions**: `model.Name{"hydra.core.lib.regex.find.returnsLeftmostLongestMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.find"}},
            argument = model.Term{
              literal = model.Literal{
                string = "ab|a"}}}},
        argument = model.Term{literal = model.Literal{string = "ab"}}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = "ab"}}}
```

##### whole-string alternation picks the matching length

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a|ab"}}}},
        argument = model.Term{literal = model.Literal{string = "ab"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### quantifier greediness picks the longest run

**Provisions**: `model.Name{"hydra.core.lib.regex.find.returnsLeftmostLongestMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.find"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a+"}}}},
        argument = model.Term{literal = model.Literal{string = "aaa"}}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = "aaa"}}}
```

#### whole-string anchors

##### matches is anchored without explicit anchors

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "abc"}}}},
        argument = model.Term{literal = model.Literal{string = "abc"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### matches rejects a proper substring

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "abc"}}}},
        argument = model.Term{literal = model.Literal{string = "xabcx"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### ^ and $ do not match at internal line breaks

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "^b$"}}}},
        argument = model.Term{literal = model.Literal{string = "a\nb\nc"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### ^ anchors to the start of the whole input, not a line

**Provisions**: `model.Name{"hydra.core.lib.regex.find.noneWhenNoMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.find"}},
            argument = model.Term{
              literal = model.Literal{
                string = "^b"}}}},
        argument = model.Term{literal = model.Literal{string = "a\nb"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### $ anchors to the end of the whole input, not a line

**Provisions**: `model.Name{"hydra.core.lib.regex.find.noneWhenNoMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.find"}},
            argument = model.Term{
              literal = model.Literal{
                string = "b$"}}}},
        argument = model.Term{literal = model.Literal{string = "b\nc"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### ^...$ spanning the whole multi-line input matches

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "^a\n.*c$"}}}},
        argument = model.Term{literal = model.Literal{string = "a\nb\nc"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### minimal-core grammar

##### character class range

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[a-z]+"}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### negated character class

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[^0-9]+"}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### negated character class rejects a member

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[^0-9]+"}}}},
        argument = model.Term{literal = model.Literal{string = "hello1"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### zero-or-one quantifier

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "colou?r"}}}},
        argument = model.Term{literal = model.Literal{string = "color"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### zero-or-one quantifier with the optional char

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "colou?r"}}}},
        argument = model.Term{literal = model.Literal{string = "colour"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### exact-count quantifier {n}

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a{3}"}}}},
        argument = model.Term{literal = model.Literal{string = "aaa"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### exact-count quantifier {n} rejects short input

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a{3}"}}}},
        argument = model.Term{literal = model.Literal{string = "aa"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### at-least quantifier {n,}

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a{2,}"}}}},
        argument = model.Term{literal = model.Literal{string = "aaaa"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### at-least quantifier {n,} rejects short input

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a{2,}"}}}},
        argument = model.Term{literal = model.Literal{string = "a"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### range quantifier {n,m}

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a{2,4}"}}}},
        argument = model.Term{literal = model.Literal{string = "aaa"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### range quantifier {n,m} rejects out-of-range

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a{2,4}"}}}},
        argument = model.Term{literal = model.Literal{string = "aaaaa"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### non-capturing group with quantifier

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "(ab)+"}}}},
        argument = model.Term{literal = model.Literal{string = "ababab"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### empty group matches the empty string

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a()b"}}}},
        argument = model.Term{literal = model.Literal{string = "ab"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### empty whole pattern matches only the empty string

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = ""}}}},
        argument = model.Term{literal = model.Literal{string = ""}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### nested groups

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "((a)(b))+"}}}},
        argument = model.Term{literal = model.Literal{string = "abab"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### alternation nested inside a group

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "(cat|dog)s"}}}},
        argument = model.Term{literal = model.Literal{string = "cats"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### alternation nested inside a group, other branch

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "(cat|dog)s"}}}},
        argument = model.Term{literal = model.Literal{string = "dogs"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### quantified group of an alternation

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "(a|b){2,3}"}}}},
        argument = model.Term{literal = model.Literal{string = "aba"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### quantified group of an alternation rejects out-of-range

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.testsMinimalCoreGrammar"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "(a|b){2,3}"}}}},
        argument = model.Term{literal = model.Literal{string = "a"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### escaping rules

##### escaped metacharacter matches literally

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.treatsEscapedMetacharactersAsLiterals"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a\\.b"}}}},
        argument = model.Term{literal = model.Literal{string = "a.b"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### escaped metacharacter does not match the wildcard behavior

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.treatsEscapedMetacharactersAsLiterals"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a\\.b"}}}},
        argument = model.Term{literal = model.Literal{string = "aXb"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### escaped star matches a literal star

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.treatsEscapedMetacharactersAsLiterals"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a\\*b"}}}},
        argument = model.Term{literal = model.Literal{string = "a*b"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### escaped open-paren matches a literal paren

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.treatsEscapedMetacharactersAsLiterals"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a\\(b"}}}},
        argument = model.Term{literal = model.Literal{string = "a(b"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### escaped pipe matches a literal pipe, not alternation

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.treatsEscapedMetacharactersAsLiterals"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a\\|b"}}}},
        argument = model.Term{literal = model.Literal{string = "a|b"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### unescaped dash at top level is a literal, not a range

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.treatsEscapedMetacharactersAsLiterals"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a-b"}}}},
        argument = model.Term{literal = model.Literal{string = "a-b"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### top-level dash does not form a range

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.treatsEscapedMetacharactersAsLiterals"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a-b"}}}},
        argument = model.Term{literal = model.Literal{string = "aXb"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### escaped dash inside a class is a literal dash

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.treatsEscapedMetacharactersAsLiterals"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[a\\-z]"}}}},
        argument = model.Term{literal = model.Literal{string = "-"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### unescaped dash forms a range inside a class

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.treatsEscapedMetacharactersAsLiterals"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[a-z]"}}}},
        argument = model.Term{literal = model.Literal{string = "-"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### escaped bracket inside a class is a literal bracket

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.treatsEscapedMetacharactersAsLiterals"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[\\]]"}}}},
        argument = model.Term{literal = model.Literal{string = "]"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### escaped caret inside a class is a literal caret (not negation)

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.treatsEscapedMetacharactersAsLiterals"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[a\\^]"}}}},
        argument = model.Term{literal = model.Literal{string = "^"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### escaped backslash inside a class is a literal backslash

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.treatsEscapedMetacharactersAsLiterals"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "[a\\\\]"}}}},
        argument = model.Term{literal = model.Literal{string = "\\"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### ill-formed patterns fail as portable no-match

##### unbalanced open paren is ill-formed, so matches is false

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.falseWhenNoMatchOrIllFormed"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "(a"}}}},
        argument = model.Term{literal = model.Literal{string = "a"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### unbalanced open paren is ill-formed, so find is none

**Provisions**: `model.Name{"hydra.core.lib.regex.find.noneWhenNoMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.find"}},
            argument = model.Term{
              literal = model.Literal{
                string = "(a"}}}},
        argument = model.Term{literal = model.Literal{string = "a"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### unbalanced open paren is ill-formed, so findAll is empty

**Provisions**: `model.Name{"hydra.core.lib.regex.findAll.emptyListWhenNoMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.findAll"}},
            argument = model.Term{
              literal = model.Literal{
                string = "(a"}}}},
        argument = model.Term{literal = model.Literal{string = "aaa"}}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

##### unbalanced open paren is ill-formed, so replace is a no-op

**Provisions**: `model.Name{"hydra.core.lib.regex.replace.unchangedWhenNoMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.regex.replace"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "(a"}}}},
            argument = model.Term{
              literal = model.Literal{
                string = "X"}}}},
        argument = model.Term{literal = model.Literal{string = "aaa"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "aaa"}}
```

##### unbalanced open paren is ill-formed, so replaceAll is a no-op

**Provisions**: `model.Name{"hydra.core.lib.regex.replaceAll.unchangedWhenNoMatch"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.regex.replaceAll"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = "(a"}}}},
            argument = model.Term{
              literal = model.Literal{
                string = "X"}}}},
        argument = model.Term{literal = model.Literal{string = "aaa"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "aaa"}}
```

##### unbalanced open paren is ill-formed, so split returns the input unsplit

**Provisions**: `model.Name{"hydra.core.lib.regex.split.singleElementListWhenNoMatchOrIllFormed"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.split"}},
            argument = model.Term{
              literal = model.Literal{
                string = "(a"}}}},
        argument = model.Term{literal = model.Literal{string = "aaa"}}}})
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "aaa"}}]}
```

##### empty alternation branch is ill-formed

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.falseWhenNoMatchOrIllFormed"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a|"}}}},
        argument = model.Term{literal = model.Literal{string = "a"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### empty character class is ill-formed

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.falseWhenNoMatchOrIllFormed"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a[]b"}}}},
        argument = model.Term{literal = model.Literal{string = "ab"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### up-to-m quantifier form is not in the minimal core, so it is ill-formed

**Provisions**: `model.Name{"hydra.core.lib.regex.matches.falseWhenNoMatchOrIllFormed"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.regex.matches"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a{,2}"}}}},
        argument = model.Term{literal = model.Literal{string = "a"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```
