<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.math / isEulersConstant

Part of [hydra.core.test.lib.math](../lib.math.md).

Generated from the kernel test module `hydra.core.test.lib.math` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/math.hydra`), which is the normative source.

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

### isEulersConstant

#### Euler's number

**Provisions**: `model.Name{"hydra.core.lib.math.e.isEulersConstant"}`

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
              variable = model.Name{"hydra.core.lib.math.roundFloat64"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 12:int32}}}}},
        argument = model.Term{variable = model.Name{"hydra.core.lib.math.e"}}}})
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 2.71828182846:float64}}}
```
