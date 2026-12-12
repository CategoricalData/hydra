<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.equality

Generated from the kernel test module `hydra.core.test.lib.equality` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/equality.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.reduction as reduction
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
```

## hydra.core.lib.equality primitives

### structuralEquivalence

#### equal integers

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### unequal integers

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

### decimalScaleSensitive

#### same value, same scale

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.decimalScaleSensitive"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.1}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.1}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### same value, different scale

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.decimalScaleSensitive"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.1}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.10}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### different value, same scale

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.decimalScaleSensitive"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              literal = model.Literal{
                decimal = 1.1}}}},
        argument = model.Term{literal = model.Literal{decimal = 1.2}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

### collectionContentsCompared

#### non-empty maps with different contents

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.collectionContentsCompared"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{string = "k1"}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{string = "k1"}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 99:int32}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### non-empty maps with same contents

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.collectionContentsCompared"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{string = "k1"}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{string = "k1"}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### decimal nested in a map value, different scale

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.collectionContentsCompared"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{string = "k"}} = model.Term{literal = model.Literal{decimal = 1.1}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{string = "k"}} = model.Term{literal = model.Literal{decimal = 1.10}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### decimal nested in a map value, same scale

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.collectionContentsCompared"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{string = "k"}} = model.Term{literal = model.Literal{decimal = 1.1}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{string = "k"}} = model.Term{literal = model.Literal{decimal = 1.1}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

### ieee754ExtendedFloatSemantics

#### NaN equal to itself

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.ieee754ExtendedFloatSemantics"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = NaN:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = NaN:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### negative zero unequal to positive zero

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.ieee754ExtendedFloatSemantics"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = -0.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### positive zero equal to itself

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.ieee754ExtendedFloatSemantics"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 0.0:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 0.0:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### ordinary equal values

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.ieee754ExtendedFloatSemantics"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.5:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### ordinary unequal values

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.ieee754ExtendedFloatSemantics"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.5:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

### structuralEquivalence

#### equal lists

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### different elements (lists)

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### different length (prefix)

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### same elements, different order

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### nested lists, equal

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              list = [
                model.Term{
                  list = [
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
                model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}}},
        argument = model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### nested lists, unequal

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              list = [
                model.Term{
                  list = [
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
                model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}}},
        argument = model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

### structuralEquivalence

#### equal sets, same construction order

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              set = set{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}},
        argument = model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### equal sets, different construction order

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              set = set{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}},
        argument = model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### different elements (sets)

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              set = set{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}},
        argument = model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### subset, not equal

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              set = set{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}},
        argument = model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

### structuralEquivalence

#### equal maps, same insertion order

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### equal maps, different insertion order

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### missing key

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### value mismatch

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 21:int32}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### nested map value, equal

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{
                  map = map{
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{
              map = map{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### nested map value, unequal

**Provisions**: `model.Name{"hydra.core.lib.equality.equal.structuralEquivalence"}`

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
              variable = model.Name{"hydra.core.lib.equality.equal"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{
                  map = map{
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{
              map = map{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 21:int32}}}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

### negatesEqual

#### equal integers

**Provisions**: `model.Name{"hydra.core.lib.equality.notEqual.negatesEqual"}`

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
              variable = model.Name{"hydra.core.lib.equality.notEqual"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 5:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### unequal integers

**Provisions**: `model.Name{"hydra.core.lib.equality.notEqual.negatesEqual"}`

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
              variable = model.Name{"hydra.core.lib.equality.notEqual"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 3:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### equal strings

**Provisions**: `model.Name{"hydra.core.lib.equality.notEqual.negatesEqual"}`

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
              variable = model.Name{"hydra.core.lib.equality.notEqual"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a"}}}},
        argument = model.Term{literal = model.Literal{string = "a"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### unequal strings

**Provisions**: `model.Name{"hydra.core.lib.equality.notEqual.negatesEqual"}`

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
              variable = model.Name{"hydra.core.lib.equality.notEqual"}},
            argument = model.Term{
              literal = model.Literal{
                string = "a"}}}},
        argument = model.Term{literal = model.Literal{string = "b"}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### equal floats

**Provisions**: `model.Name{"hydra.core.lib.equality.notEqual.negatesEqual"}`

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
              variable = model.Name{"hydra.core.lib.equality.notEqual"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.5:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 1.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### unequal floats

**Provisions**: `model.Name{"hydra.core.lib.equality.notEqual.negatesEqual"}`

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
              variable = model.Name{"hydra.core.lib.equality.notEqual"}},
            argument = model.Term{
              literal = model.Literal{
                float = model.FloatValue{
                  float64 = 1.5:float64}}}}},
        argument = model.Term{
          literal = model.Literal{
            float = model.FloatValue{
              float64 = 2.5:float64}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

### negatesEqualOnCollections

#### equal lists

**Provisions**: `model.Name{"hydra.core.lib.equality.notEqual.negatesEqualOnCollections"}`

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
              variable = model.Name{"hydra.core.lib.equality.notEqual"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### unequal lists (order)

**Provisions**: `model.Name{"hydra.core.lib.equality.notEqual.negatesEqualOnCollections"}`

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
              variable = model.Name{"hydra.core.lib.equality.notEqual"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### equal sets, different order

**Provisions**: `model.Name{"hydra.core.lib.equality.notEqual.negatesEqualOnCollections"}`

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
              variable = model.Name{"hydra.core.lib.equality.notEqual"}},
            argument = model.Term{
              set = set{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}},
        argument = model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### unequal sets

**Provisions**: `model.Name{"hydra.core.lib.equality.notEqual.negatesEqualOnCollections"}`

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
              variable = model.Name{"hydra.core.lib.equality.notEqual"}},
            argument = model.Term{
              set = set{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}},
        argument = model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### equal maps, different insertion order

**Provisions**: `model.Name{"hydra.core.lib.equality.notEqual.negatesEqualOnCollections"}`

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
              variable = model.Name{"hydra.core.lib.equality.notEqual"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### unequal maps

**Provisions**: `model.Name{"hydra.core.lib.equality.notEqual.negatesEqualOnCollections"}`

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
              variable = model.Name{"hydra.core.lib.equality.notEqual"}},
            argument = model.Term{
              map = map{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}}}}},
        argument = model.Term{
          map = map{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}}}})
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```
