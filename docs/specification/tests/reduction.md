<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.reduction

Generated from the kernel test module `hydra.core.test.reduction` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/reduction.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.errors as errors
import hydra.core.lib.eithers as eithers
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.reduction as reduction
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
import hydra.core.typing as typing
```

## reduction

### beta reduction

#### identity function applied to literal

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              variable = model.Name{"x"}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

#### constant function

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}
```

#### nested application

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"y"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"x"}}}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 2:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}
```

### monomorphic primitives

#### toUpper on lowercase

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.strings.toUpper"}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "HELLO"}}
```

#### toUpper on mixed case

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.strings.toUpper"}},
        argument = model.Term{literal = model.Literal{string = "Hello World"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "HELLO WORLD"}}
```

#### toUpper on empty string

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.strings.toUpper"}},
        argument = model.Term{literal = model.Literal{string = ""}}}})
expected: print.model.term model.Term{literal = model.Literal{string = ""}}
```

#### toLower on uppercase

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.strings.toLower"}},
        argument = model.Term{literal = model.Literal{string = "HELLO"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "hello"}}
```

#### string length

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.strings.length"}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}
```

#### string length of empty

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.strings.length"}},
        argument = model.Term{literal = model.Literal{string = ""}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}
```

#### add two positive integers

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.add"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 3:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 8:int32}}}
```

#### add negative and positive

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.add"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = -10:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -7:int32}}}
```

#### add with zero

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.add"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

#### subtract integers

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.sub"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 10:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}}
```

#### multiply integers

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.mul"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 6:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 7:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

#### multiply by zero

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.mul"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 100:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 0:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}
```

#### divide integers

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.div"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 20:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 4:int32}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}}
```

#### modulo

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.mod"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 17:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}
```

#### splitOn basic

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.splitOn"}},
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

#### cat2 strings

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.concat2"}},
            argument = model.Term{
              literal = model.Literal{
                string = "hello"}}}},
        argument = model.Term{literal = model.Literal{string = "world"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "helloworld"}}
```

### polymorphic primitives

#### length of integer list

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.length"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}
```

#### length of string list

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.length"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}
```

#### length of empty list

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.length"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}
```

#### length of single element list

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.length"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{boolean = true}}]}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}
```

#### maybeHead of integer list

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.head"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}]}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}}
```

#### maybeHead of string list

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.head"}},
        argument = model.Term{
          list = [model.Term{literal = model.Literal{string = "first"}}, model.Term{literal = model.Literal{string = "second"}}]}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = "first"}}}
```

#### maybeLast of integer list

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.lists.last"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}]}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}
```

#### concat two integer lists

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.concat2"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}
```

#### concat with empty list

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.lists.concat2"}},
            argument = model.Term{
              list = []⟨model.Term⟩}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

#### reverse integer list

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.reverse"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

#### reverse empty list

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.lists.reverse"}},
        argument = model.Term{list = []⟨model.Term⟩}}})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

### nullary primitives

#### empty set has size zero

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.sets.size"}},
        argument = model.Term{variable = model.Name{"hydra.core.lib.sets.empty"}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}
```

### literals as values

#### integer literal is a value

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

#### negative integer literal

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -17:int32}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -17:int32}}}
```

#### zero integer literal

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}
```

#### string literal is a value

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{literal = model.Literal{string = "hello"}})
expected: print.model.term model.Term{literal = model.Literal{string = "hello"}}
```

#### empty string literal

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{literal = model.Literal{string = ""}})
expected: print.model.term model.Term{literal = model.Literal{string = ""}}
```

#### string with special characters

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{literal = model.Literal{string = "hello\nworld\ttab"}})
expected: print.model.term model.Term{literal = model.Literal{string = "hello\nworld\ttab"}}
```

#### boolean true is a value

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{literal = model.Literal{boolean = true}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### boolean false is a value

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{literal = model.Literal{boolean = false}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### float literal is a value

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.14:float64}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.14:float64}}}
```

#### negative float literal

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{literal = model.Literal{float = model.FloatValue{float64 = -2.718:float64}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -2.718:float64}}}
```

#### zero float literal

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 0.0:float64}}}
```

### list reduction

#### empty list is a value

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{list = []⟨model.Term⟩})
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

#### list of literals is a value

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      list = [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

#### list with reducible element

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      list = [
        model.Term{
          application = model.Application{
            function = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}}]})
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}]}
```

### optional reduction

#### nothing is a value

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{optional = none⟨model.Term⟩})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

#### just literal is a value

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}}
```

#### just with reducible content

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      optional = given model.Term{
          application = model.Application{
            function = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}}
```

### alpha conversion

#### variable at top level

```
actual: print.model.term (reduction.alphaConvert model.Name{"x"} model.Name{"y"} model.Term{variable = model.Name{"x"}})
expected: print.model.term model.Term{variable = model.Name{"y"}}
```

#### variable in list

```
actual: print.model.term
  (reduction.alphaConvert
    model.Name{"x"}
    model.Name{"y"}
    model.Term{
      list = [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
        model.Term{variable = model.Name{"x"}}]})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
      model.Term{variable = model.Name{"y"}}]}
```

#### lambda with different variable is transparent

```
actual: print.model.term
  (reduction.alphaConvert
    model.Name{"x"}
    model.Name{"y"}
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"z"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            model.Term{variable = model.Name{"x"}},
            model.Term{variable = model.Name{"z"}}]}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"z"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
          model.Term{variable = model.Name{"y"}},
          model.Term{variable = model.Name{"z"}}]}}}
```

#### lambda with same variable is opaque

```
actual: print.model.term
  (reduction.alphaConvert
    model.Name{"x"}
    model.Name{"y"}
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            model.Term{variable = model.Name{"x"}},
            model.Term{variable = model.Name{"z"}}]}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
          model.Term{variable = model.Name{"x"}},
          model.Term{variable = model.Name{"z"}}]}}}
```

#### nested lambda outer variable

```
actual: print.model.term
  (reduction.alphaConvert
    model.Name{"x"}
    model.Name{"y"}
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"a"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"b"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              variable = model.Name{"x"}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"a"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"b"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            variable = model.Name{"y"}}}}}}
```

#### nested lambda shadows outer

```
actual: print.model.term
  (reduction.alphaConvert
    model.Name{"x"}
    model.Name{"z"}
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              variable = model.Name{"x"}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"y"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            variable = model.Name{"x"}}}}}}
```

#### application with variable

```
actual: print.model.term
  (reduction.alphaConvert
    model.Name{"x"}
    model.Name{"y"}
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"f"}},
        argument = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"f"}},
      argument = model.Term{variable = model.Name{"y"}}}}
```

#### application with both variables same

```
actual: print.model.term
  (reduction.alphaConvert
    model.Name{"x"}
    model.Name{"y"}
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"x"}},
        argument = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"y"}},
      argument = model.Term{variable = model.Name{"y"}}}}
```

### contraction rules

#### projection selects the field

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          project = model.Projection{
            typeName = model.Name{"Person"},
            fieldName = model.Name{"firstName"}}},
        argument = model.Term{
          record = model.Record{
            typeName = model.Name{"Person"},
            fields = [
              model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
              model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "Alice"}}
```

#### projection selects a non-first field

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          project = model.Projection{
            typeName = model.Name{"Person"},
            fieldName = model.Name{"age"}}},
        argument = model.Term{
          record = model.Record{
            typeName = model.Name{"Person"},
            fields = [
              model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
              model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}
```

#### case applies the matching handler to the payload

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          cases = model.CaseStatement{
            typeName = model.Name{"Number"},
            default = none⟨model.Term⟩,
            cases = [
              model.CaseAlternative{
                name = model.Name{"int"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"i"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{variable = model.Name{"i"}}}}},
              model.CaseAlternative{
                name = model.Name{"float"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"f"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 0:int32}}}}}}]}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"Number"},
            field = model.Field{
              name = model.Name{"int"},
              term = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 5:int32}}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}
```

#### case applies the handler of the other variant

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          cases = model.CaseStatement{
            typeName = model.Name{"Number"},
            default = none⟨model.Term⟩,
            cases = [
              model.CaseAlternative{
                name = model.Name{"int"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"i"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{variable = model.Name{"i"}}}}},
              model.CaseAlternative{
                name = model.Name{"float"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"f"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 0:int32}}}}}}]}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"Number"},
            field = model.Field{
              name = model.Name{"float"},
              term = model.Term{
                literal = model.Literal{
                  float = model.FloatValue{
                    float32 = 1.5:float32}}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}
```

#### case default is returned, not applied to the payload

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          cases = model.CaseStatement{
            typeName = model.Name{"Number"},
            default = given model.Term{
                literal = model.Literal{
                  string = "other"}},
            cases = [
              model.CaseAlternative{
                name = model.Name{"int"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"i"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      literal = model.Literal{
                        string = "int"}}}}}]}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"Number"},
            field = model.Field{
              name = model.Name{"float"},
              term = model.Term{
                literal = model.Literal{
                  float = model.FloatValue{
                    float32 = 1.0:float32}}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "other"}}
```

#### case with a matching handler ignores the default

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          cases = model.CaseStatement{
            typeName = model.Name{"Number"},
            default = given model.Term{
                literal = model.Literal{
                  string = "other"}},
            cases = [
              model.CaseAlternative{
                name = model.Name{"int"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"i"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{variable = model.Name{"i"}}}}}]}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"Number"},
            field = model.Field{
              name = model.Name{"int"},
              term = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 7:int32}}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}}
```

#### case without a handler or default fails

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. "<<unexpected success>>")
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          cases = model.CaseStatement{
            typeName = model.Name{"Number"},
            default = none⟨model.Term⟩,
            cases = [
              model.CaseAlternative{
                name = model.Name{"int"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"i"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{variable = model.Name{"i"}}}}}]}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"Number"},
            field = model.Field{
              name = model.Name{"float"},
              term = model.Term{
                literal = model.Literal{
                  float = model.FloatValue{
                    float32 = 1.0:float32}}}}}}}})
expected: "<<eval error>>"
```

#### unwrap removes the wrapper

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{unwrap = model.Name{"StringAlias"}},
        argument = model.Term{
          wrap = model.WrappedTerm{
            typeName = model.Name{"StringAlias"},
            body = model.Term{
              literal = model.Literal{
                string = "hello"}}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "hello"}}
```

#### projection applied to a non-record fails

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. "<<unexpected success>>")
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          project = model.Projection{
            typeName = model.Name{"Person"},
            fieldName = model.Name{"firstName"}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: "<<eval error>>"
```

#### surplus arguments are applied to the primitive's result

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.functions.identity"}},
            argument = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 7:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}}
```

#### unsaturated primitive application is left unchanged

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"hydra.core.lib.math.add"}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 1:int32}}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"hydra.core.lib.math.add"}},
      argument = model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            int32 = 1:int32}}}}}
```

### evaluation strategy

#### eager evaluation does not reduce under a lambda

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 2:int32}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.math.add"}},
              argument = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 1:int32}}}}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 2:int32}}}}}}}
```

#### eager evaluation reduces list elements

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      list = [
        model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 2:int32}}}}}]})
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

#### lazy evaluation does not descend into list elements

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    false
    model.Term{
      list = [
        model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.math.add"}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 2:int32}}}}}]})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.math.add"}},
              argument = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 1:int32}}}}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 2:int32}}}}}]}
```

#### lazy evaluation reduces primitive arguments on demand

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    false
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.math.add"}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.add"}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 1:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}
```

#### lazy evaluation agrees with eager on a beta redex

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    false
    model.Term{
      application = model.Application{
        function = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.add"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 41:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

#### eager evaluation agrees with lazy on a beta redex

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.lib.math.add"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 41:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

### type reduction

#### unit type unchanged

```
actual: eithers.either⟨errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:errors.Error. "<<type reduction error>>")
  (λt:model.Type. print.model.type t)
  (reduction.betaReduceType⟨typing.InferenceContext⟩ testGraph.testContext testGraph.testGraph model.Type{`unit`})
expected: print.model.type model.Type{`unit`}
```

#### string type unchanged

```
actual: eithers.either⟨errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:errors.Error. "<<type reduction error>>")
  (λt:model.Type. print.model.type t)
  (reduction.betaReduceType⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    model.Type{literal = model.LiteralType{`string`}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

#### int32 type unchanged

```
actual: eithers.either⟨errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:errors.Error. "<<type reduction error>>")
  (λt:model.Type. print.model.type t)
  (reduction.betaReduceType⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

#### identity type applied to string

```
actual: eithers.either⟨errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:errors.Error. "<<type reduction error>>")
  (λt:model.Type. print.model.type t)
  (reduction.betaReduceType⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    model.Type{
      application = model.ApplicationType{
        function = model.Type{
          forall = model.ForallType{
            parameter = model.Name{"t"},
            body = model.Type{
              function = model.FunctionType{
                domain = model.Type{
                  variable = model.Name{"t"}},
                codomain = model.Type{
                  variable = model.Name{"t"}}}}}},
        argument = model.Type{literal = model.LiteralType{`string`}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{literal = model.LiteralType{`string`}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

#### constant type ignores argument

```
actual: eithers.either⟨errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:errors.Error. "<<type reduction error>>")
  (λt:model.Type. print.model.type t)
  (reduction.betaReduceType⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    model.Type{
      application = model.ApplicationType{
        function = model.Type{
          forall = model.ForallType{
            parameter = model.Name{"x"},
            body = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}},
        argument = model.Type{literal = model.LiteralType{`boolean`}}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

#### nested forall first application

```
actual: eithers.either⟨errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:errors.Error. "<<type reduction error>>")
  (λt:model.Type. print.model.type t)
  (reduction.betaReduceType⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    model.Type{
      application = model.ApplicationType{
        function = model.Type{
          forall = model.ForallType{
            parameter = model.Name{"x"},
            body = model.Type{
              forall = model.ForallType{
                parameter = model.Name{"y"},
                body = model.Type{
                  function = model.FunctionType{
                    domain = model.Type{
                      variable = model.Name{"x"}},
                    codomain = model.Type{
                      variable = model.Name{"y"}}}}}}}},
        argument = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"y"},
      body = model.Type{
        function = model.FunctionType{
          domain = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}},
          codomain = model.Type{
            variable = model.Name{"y"}}}}}}
```

#### nested forall both applications

```
actual: eithers.either⟨errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:errors.Error. "<<type reduction error>>")
  (λt:model.Type. print.model.type t)
  (reduction.betaReduceType⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    model.Type{
      application = model.ApplicationType{
        function = model.Type{
          application = model.ApplicationType{
            function = model.Type{
              forall = model.ForallType{
                parameter = model.Name{"x"},
                body = model.Type{
                  forall = model.ForallType{
                    parameter = model.Name{"y"},
                    body = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"x"}},
                        codomain = model.Type{
                          variable = model.Name{"y"}}}}}}}},
            argument = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}},
        argument = model.Type{literal = model.LiteralType{`string`}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

#### list type applied

```
actual: eithers.either⟨errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:errors.Error. "<<type reduction error>>")
  (λt:model.Type. print.model.type t)
  (reduction.betaReduceType⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    model.Type{
      application = model.ApplicationType{
        function = model.Type{
          forall = model.ForallType{
            parameter = model.Name{"a"},
            body = model.Type{
              list = model.Type{
                variable = model.Name{"a"}}}}},
        argument = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

#### optional type applied

```
actual: eithers.either⟨errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:errors.Error. "<<type reduction error>>")
  (λt:model.Type. print.model.type t)
  (reduction.betaReduceType⟨typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    model.Type{
      application = model.ApplicationType{
        function = model.Type{
          forall = model.ForallType{
            parameter = model.Name{"a"},
            body = model.Type{
              optional = model.Type{
                variable = model.Name{"a"}}}}},
        argument = model.Type{literal = model.LiteralType{`string`}}}})
expected: print.model.type model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
```

### etaExpandTerm

#### integer literal unchanged

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:errors.Error. "eta expansion failed")
  (λt:model.Term. print.model.term t)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

#### string list unchanged

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:errors.Error. "eta expansion failed")
  (λt:model.Term. print.model.term t)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [model.Term{literal = model.Literal{string = "foo"}}, model.Term{literal = model.Literal{string = "bar"}}]})
expected: print.model.term
  model.Term{
    list = [model.Term{literal = model.Literal{string = "foo"}}, model.Term{literal = model.Literal{string = "bar"}}]}
```

#### fully applied binary function unchanged

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:errors.Error. "eta expansion failed")
  (λt:model.Term. print.model.term t)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.splitOn"}},
            argument = model.Term{
              literal = model.Literal{
                string = "foo"}}}},
        argument = model.Term{literal = model.Literal{string = "bar"}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.strings.splitOn"}},
          argument = model.Term{
            literal = model.Literal{
              string = "foo"}}}},
      argument = model.Term{literal = model.Literal{string = "bar"}}}}
```

#### lambda with fully applied primitive unchanged

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:errors.Error. "eta expansion failed")
  (λt:model.Term. print.model.term t)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.lib.strings.splitOn"}},
                argument = model.Term{
                  literal = model.Literal{
                    string = ","}}}},
            argument = model.Term{
              variable = model.Name{"x"}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.strings.splitOn"}},
              argument = model.Term{
                literal = model.Literal{
                  string = ","}}}},
          argument = model.Term{
            variable = model.Name{"x"}}}}}}
```

#### lambda returning constant unchanged

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:errors.Error. "eta expansion failed")
  (λt:model.Term. print.model.term t)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            int32 = 42:int32}}}}}
```

#### bare unary primitive unchanged

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:errors.Error. "eta expansion failed")
  (λt:model.Term. print.model.term t)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}})
expected: print.model.term model.Term{variable = model.Name{"hydra.core.lib.strings.toLower"}}
```

#### bare binary primitive unchanged

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:errors.Error. "eta expansion failed")
  (λt:model.Term. print.model.term t)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{variable = model.Name{"hydra.core.lib.strings.splitOn"}})
expected: print.model.term model.Term{variable = model.Name{"hydra.core.lib.strings.splitOn"}}
```

#### partially applied binary primitive expands to one lambda

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:errors.Error. "eta expansion failed")
  (λt:model.Term. print.model.term t)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.strings.splitOn"}},
        argument = model.Term{variable = model.Name{"foo"}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"v1"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.strings.splitOn"}},
              argument = model.Term{
                variable = model.Name{"foo"}}}},
          argument = model.Term{
            variable = model.Name{"v1"}}}}}}
```

#### projection expands to lambda

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:errors.Error. "eta expansion failed")
  (λt:model.Term. print.model.term t)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{project = model.Projection{typeName = model.Name{"Person"}, fieldName = model.Name{"firstName"}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"v1"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        application = model.Application{
          function = model.Term{
            project = model.Projection{
              typeName = model.Name{"Person"},
              fieldName = model.Name{"firstName"}}},
          argument = model.Term{
            variable = model.Name{"v1"}}}}}}
```

#### partial application inside lambda expands

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:errors.Error. "eta expansion failed")
  (λt:model.Term. print.model.term t)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.splitOn"}},
            argument = model.Term{
              variable = model.Name{"x"}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"v1"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.strings.splitOn"}},
                  argument = model.Term{
                    variable = model.Name{"x"}}}},
              argument = model.Term{
                variable = model.Name{"v1"}}}}}}}}
```

#### let with constant body unchanged

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:errors.Error. "eta expansion failed")
  (λt:model.Term. print.model.term t)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"foo"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 137:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"foo"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 137:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            int32 = 42:int32}}}}}
```

#### let with bare primitive value unchanged

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:errors.Error. "eta expansion failed")
  (λt:model.Term. print.model.term t)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"foo"},
            term = model.Term{variable = model.Name{"hydra.core.lib.strings.splitOn"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"foo"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"foo"},
          term = model.Term{variable = model.Name{"hydra.core.lib.strings.splitOn"}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"foo"}}}}
```

#### fully applied unary unchanged

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:errors.Error. "eta expansion failed")
  (λt:model.Term. print.model.term t)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"hydra.core.lib.strings.toLower"}},
        argument = model.Term{literal = model.Literal{string = "FOO"}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        variable = model.Name{"hydra.core.lib.strings.toLower"}},
      argument = model.Term{literal = model.Literal{string = "FOO"}}}}
```

#### partial application in list expands

```
actual: eithers.either⟨errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:errors.Error. "eta expansion failed")
  (λt:model.Term. print.model.term t)
  (reduction.etaExpandTypedTerm
    testGraph.testContext
    testGraph.testGraph
    model.Term{
      list = [
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{list = [model.Term{literal = model.Literal{string = "foo"}}]}}},
        model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.splitOn"}},
            argument = model.Term{literal = model.Literal{string = "bar"}}}}]})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"x"},
          domain = none⟨model.Type⟩,
          body = model.Term{list = [model.Term{literal = model.Literal{string = "foo"}}]}}},
      model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"v1"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.strings.splitOn"}},
                  argument = model.Term{
                    literal = model.Literal{
                      string = "bar"}}}},
              argument = model.Term{
                variable = model.Name{"v1"}}}}}}]}
```
