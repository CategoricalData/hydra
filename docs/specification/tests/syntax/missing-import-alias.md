<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / missing import alias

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

### missing import alias

#### a bare import does not make its last segment an alias: the error names the missing alias

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. "ok")
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (packaging.ModuleName{"hydra.core.lib.math"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.core.lib.math.cos"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (packaging.ModuleName{"math"}, sets.fromList⟨model.Name⟩ [model.Name{"math.cos"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    "module test.alias\n\nimport hydra.core.lib.math\n\nterm foo = math.cos\n")
expected: "math.cos: no binding; did you mean `import hydra.core.lib.math as math`?"
```

#### an 'as math' import still resolves math.cos

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. "ok")
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (packaging.ModuleName{"hydra.core.lib.math"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.core.lib.math.cos"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (packaging.ModuleName{"math"}, sets.fromList⟨model.Name⟩ [model.Name{"math.cos"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    "module test.alias\n\nimport hydra.core.lib.math as math\n\nterm foo = math.cos\n")
expected: "ok"
```

#### an absolute name that resolves in a module in scope is not flagged

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. "ok")
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (packaging.ModuleName{"hydra.core.lib.math"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.core.lib.math.cos"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (packaging.ModuleName{"math"}, sets.fromList⟨model.Name⟩ [model.Name{"math.cos"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    "module test.alias\n\nimport hydra.core.lib.math\nimport math\n\nterm foo = math.cos\n")
expected: "ok"
```
