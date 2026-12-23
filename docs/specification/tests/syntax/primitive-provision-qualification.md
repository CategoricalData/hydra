<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / primitive provision qualification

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

### primitive provision qualification

#### a primitive's @requirement provision name qualifies as '<module>.<primitive>.<name>' (#711/#837)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module.
    let defs:(list packaging.Definition) := packaging.Module/definitions m in
    let metas:(list packaging.EntityMetadata) := optionals.givens⟨packaging.EntityMetadata⟩
        (lists.map⟨packaging.Definition⟩⟨optional packaging.EntityMetadata⟩
          (λd:packaging.Definition. case packaging.Definition d {
              primitive = λpd:packaging.PrimitiveDefinition. packaging.PrimitiveDefinition/metadata
                    pd})
          defs) in
    optionals.match⟨packaging.EntityMetadata⟩⟨string⟩
      (lists.head⟨packaging.EntityMetadata⟩ metas)
      ""
      (λem:packaging.EntityMetadata.
        let provs:(list packaging.Provision) := packaging.EntityMetadata/provisions em
        in optionals.match⟨packaging.Provision⟩⟨string⟩
          (lists.head⟨packaging.Provision⟩ provs)
          ""
          (λp:packaging.Provision. model.Name/ (packaging.Provision/name p))))
  (parse.packaging.parseModule
    "module test.prov\n\n## A test primitive.\n##\n## @requirement appliesThing: the thing is applied\nprimitive apply (arg: int32) : int32")
expected: "test.prov.apply.appliesThing"
```
