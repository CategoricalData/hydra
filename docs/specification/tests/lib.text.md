<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.text

Generated from the kernel test module `hydra.core.test.lib.text` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/text.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.reduction as reduction
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
```

## hydra.core.lib.text primitives

### decodeUtf8

#### decodesValidUtf8

##### empty bytes

**Provisions**: `model.Name{"hydra.core.lib.text.decodeUtf8.decodesValidUtf8"}`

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
          variable = model.Name{"hydra.core.lib.text.decodeUtf8"}},
        argument = model.Term{literal = model.Literal{binary = "":binary}}}})
expected: print.model.term
  model.Term{either = (right model.Term{literal = model.Literal{string = ""}})⟨model.Term⟩⟨model.Term⟩}
```

##### ASCII text

**Provisions**: `model.Name{"hydra.core.lib.text.decodeUtf8.decodesValidUtf8"}`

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
          variable = model.Name{"hydra.core.lib.text.decodeUtf8"}},
        argument = model.Term{
          literal = model.Literal{
            binary = "aGVsbG8=":binary}}}})
expected: print.model.term
  model.Term{either = (right model.Term{literal = model.Literal{string = "hello"}})⟨model.Term⟩⟨model.Term⟩}
```

##### multi-byte UTF-8 text

**Provisions**: `model.Name{"hydra.core.lib.text.decodeUtf8.decodesValidUtf8"}`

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
          variable = model.Name{"hydra.core.lib.text.decodeUtf8"}},
        argument = model.Term{
          literal = model.Literal{
            binary = "w6l2w6luZW1lbnQ=":binary}}}})
expected: print.model.term
  model.Term{either = (right model.Term{literal = model.Literal{string = "événement"}})⟨model.Term⟩⟨model.Term⟩}
```

#### leftOnInvalidUtf8

##### invalid lone continuation byte

**Provisions**: `model.Name{"hydra.core.lib.text.decodeUtf8.leftOnInvalidUtf8"}`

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
          variable = model.Name{"hydra.core.lib.eithers.isLeft"}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.text.decodeUtf8"}},
            argument = model.Term{
              literal = model.Literal{
                binary = "gA==":binary}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

### encodesExactUtf8Bytes

#### empty string

**Provisions**: `model.Name{"hydra.core.lib.text.encodeUtf8.encodesExactUtf8Bytes"}`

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
          variable = model.Name{"hydra.core.lib.text.encodeUtf8"}},
        argument = model.Term{literal = model.Literal{string = ""}}}})
expected: print.model.term model.Term{literal = model.Literal{binary = "":binary}}
```

#### ASCII text

**Provisions**: `model.Name{"hydra.core.lib.text.encodeUtf8.encodesExactUtf8Bytes"}`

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
          variable = model.Name{"hydra.core.lib.text.encodeUtf8"}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{binary = "aGVsbG8=":binary}}
```

#### multi-byte UTF-8 text

**Provisions**: `model.Name{"hydra.core.lib.text.encodeUtf8.encodesExactUtf8Bytes"}`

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
          variable = model.Name{"hydra.core.lib.text.encodeUtf8"}},
        argument = model.Term{literal = model.Literal{string = "événement"}}}})
expected: print.model.term model.Term{literal = model.Literal{binary = "w6l2w6luZW1lbnQ=":binary}}
```
