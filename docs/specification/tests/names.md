<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.names

Generated from the kernel test module `hydra.core.test.names` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/names.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.model as model
import hydra.core.names as names
import hydra.core.testing as testing
```

## names

### composeProvisionName

#### definition with namespace

```
actual: model.Name/ (names.composeProvisionName model.Name{"hydra.core.lib.lists.concat"} "emptyLists")
expected: "hydra.core.lib.lists.concat.emptyLists"
```

#### local name with no namespace

```
actual: model.Name/ (names.composeProvisionName model.Name{"concat"} "emptyLists")
expected: "concat.emptyLists"
```

#### module name as the enclosing entity

```
actual: model.Name/ (names.composeProvisionName model.Name{"hydra.core.model"} "termOrdering")
expected: "hydra.core.model.termOrdering"
```

#### composing onto an already-composed provision name (module > definition > provision)

```
actual: model.Name/
  (names.composeProvisionName (names.composeProvisionName model.Name{"hydra.core.lib.lists"} "concat") "emptyLists")
expected: "hydra.core.lib.lists.concat.emptyLists"
```
