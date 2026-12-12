<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.logic

Generated from the kernel test module `hydra.core.test.lib.logic` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/logic.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.reduction as reduction
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
```

## hydra.core.lib.logic primitives

### and

#### trueOnlyWhenBothTrue

##### true and true

**Provisions**: `model.Name{"hydra.core.lib.logic.and.trueOnlyWhenBothTrue"}`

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
              variable = model.Name{"hydra.core.lib.logic.and"}},
            argument = model.Term{
              literal = model.Literal{
                boolean = true}}}},
        argument = model.Term{literal = model.Literal{boolean = true}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### true and false

**Provisions**: `model.Name{"hydra.core.lib.logic.and.trueOnlyWhenBothTrue"}`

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
              variable = model.Name{"hydra.core.lib.logic.and"}},
            argument = model.Term{
              literal = model.Literal{
                boolean = true}}}},
        argument = model.Term{literal = model.Literal{boolean = false}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### false and true

**Provisions**: `model.Name{"hydra.core.lib.logic.and.trueOnlyWhenBothTrue"}`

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
              variable = model.Name{"hydra.core.lib.logic.and"}},
            argument = model.Term{
              literal = model.Literal{
                boolean = false}}}},
        argument = model.Term{literal = model.Literal{boolean = true}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### false and false

**Provisions**: `model.Name{"hydra.core.lib.logic.and.trueOnlyWhenBothTrue"}`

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
              variable = model.Name{"hydra.core.lib.logic.and"}},
            argument = model.Term{
              literal = model.Literal{
                boolean = false}}}},
        argument = model.Term{literal = model.Literal{boolean = false}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

### ifElse

#### selectsBranchByCondition

##### true condition returns then

**Provisions**: `model.Name{"hydra.core.lib.logic.ifElse.selectsBranchByCondition"}`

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
                  variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                argument = model.Term{
                  literal = model.Literal{
                    boolean = true}}}},
            argument = model.Term{
              literal = model.Literal{
                boolean = true}}}},
        argument = model.Term{literal = model.Literal{boolean = false}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### false condition returns else

**Provisions**: `model.Name{"hydra.core.lib.logic.ifElse.selectsBranchByCondition"}`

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
                  variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                argument = model.Term{
                  literal = model.Literal{
                    boolean = false}}}},
            argument = model.Term{
              literal = model.Literal{
                boolean = true}}}},
        argument = model.Term{literal = model.Literal{boolean = false}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### true selects first int

**Provisions**: `model.Name{"hydra.core.lib.logic.ifElse.selectsBranchByCondition"}`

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
                  variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                argument = model.Term{
                  literal = model.Literal{
                    boolean = true}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 0:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

##### false selects second int

**Provisions**: `model.Name{"hydra.core.lib.logic.ifElse.selectsBranchByCondition"}`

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
                  variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                argument = model.Term{
                  literal = model.Literal{
                    boolean = false}}}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 0:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}
```

##### true selects first string

**Provisions**: `model.Name{"hydra.core.lib.logic.ifElse.selectsBranchByCondition"}`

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
                  variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                argument = model.Term{
                  literal = model.Literal{
                    boolean = true}}}},
            argument = model.Term{
              literal = model.Literal{
                string = "yes"}}}},
        argument = model.Term{literal = model.Literal{string = "no"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "yes"}}
```

##### false selects second string

**Provisions**: `model.Name{"hydra.core.lib.logic.ifElse.selectsBranchByCondition"}`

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
                  variable = model.Name{"hydra.core.lib.logic.ifElse"}},
                argument = model.Term{
                  literal = model.Literal{
                    boolean = false}}}},
            argument = model.Term{
              literal = model.Literal{
                string = "yes"}}}},
        argument = model.Term{literal = model.Literal{string = "no"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "no"}}
```

### not

#### negatesBoolean

##### not true

**Provisions**: `model.Name{"hydra.core.lib.logic.not.negatesBoolean"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.logic.not"}},
        argument = model.Term{literal = model.Literal{boolean = true}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

##### not false

**Provisions**: `model.Name{"hydra.core.lib.logic.not.negatesBoolean"}`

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
        function = model.Term{variable = model.Name{"hydra.core.lib.logic.not"}},
        argument = model.Term{literal = model.Literal{boolean = false}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

### or

#### trueWhenEitherTrue

##### true or true

**Provisions**: `model.Name{"hydra.core.lib.logic.or.trueWhenEitherTrue"}`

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
              variable = model.Name{"hydra.core.lib.logic.or"}},
            argument = model.Term{
              literal = model.Literal{
                boolean = true}}}},
        argument = model.Term{literal = model.Literal{boolean = true}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### true or false

**Provisions**: `model.Name{"hydra.core.lib.logic.or.trueWhenEitherTrue"}`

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
              variable = model.Name{"hydra.core.lib.logic.or"}},
            argument = model.Term{
              literal = model.Literal{
                boolean = true}}}},
        argument = model.Term{literal = model.Literal{boolean = false}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### false or true

**Provisions**: `model.Name{"hydra.core.lib.logic.or.trueWhenEitherTrue"}`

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
              variable = model.Name{"hydra.core.lib.logic.or"}},
            argument = model.Term{
              literal = model.Literal{
                boolean = false}}}},
        argument = model.Term{literal = model.Literal{boolean = true}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

##### false or false

**Provisions**: `model.Name{"hydra.core.lib.logic.or.trueWhenEitherTrue"}`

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
              variable = model.Name{"hydra.core.lib.logic.or"}},
            argument = model.Term{
              literal = model.Literal{
                boolean = false}}}},
        argument = model.Term{literal = model.Literal{boolean = false}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```
